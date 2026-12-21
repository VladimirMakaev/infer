/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
#include <utility>

// The IR does not record the constraints of a constructor, which only a member
// of a templated class can have, so for such a class std::make_shared keeps
// the previous selection: the first matching constructor in declaration order.
// Each class sets [marker] to 7 in the constructor C++ selects; a [_bad] test
// dereferences null when 7 is set, an [_ok] test when it is not.
namespace constructor_overload_viability {

struct Arg {};

// the unsatisfied constraint leaves the constructor taking a const reference
template <bool Enabled>
struct Constrained {
  int marker;
  Constrained(const Arg&) : marker(7) {}
  Constrained(Arg&&)
    requires(Enabled)
      : marker(1) {}
};

int unsatisfied_constraint_bad() {
  auto p = std::make_shared<Constrained<false>>(Arg{});
  if (p->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int unsatisfied_constraint_ok() {
  auto p = std::make_shared<Constrained<false>>(Arg{});
  if (p->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// control: the satisfied constraint makes the rvalue reference constructor the
// best one, here the first matching one too
template <bool Enabled>
struct ConstrainedFirst {
  int marker;
  ConstrainedFirst(Arg&&)
    requires(Enabled)
      : marker(7) {}
  ConstrainedFirst(const Arg&) : marker(1) {}
};

int satisfied_constraint_bad() {
  auto p = std::make_shared<ConstrainedFirst<true>>(Arg{});
  if (p->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int satisfied_constraint_ok() {
  auto p = std::make_shared<ConstrainedFirst<true>>(Arg{});
  if (p->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// the satisfied constraint in the other declaration order: the first matching
// constructor is not the one C++ selects, and is not instantiated either, so
// the marker is unknown
template <bool Enabled>
struct ConstrainedLast {
  int marker;
  ConstrainedLast(const Arg&) : marker(1) {}
  ConstrainedLast(Arg&&)
    requires(Enabled)
      : marker(7) {}
};

int satisfied_constraint_reversed_bad() {
  auto p = std::make_shared<ConstrainedLast<true>>(Arg{});
  if (p->marker == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// FP: the marker is unknown
int FP_satisfied_constraint_reversed_ok() {
  auto p = std::make_shared<ConstrainedLast<true>>(Arg{});
  if (p->marker != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

} // namespace constructor_overload_viability
