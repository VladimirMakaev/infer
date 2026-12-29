/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <optional>
#include <utility>

// The models of std::optional build the payload with the constructor that
// overload resolution picks: an rvalue selects the move constructor even when
// the copy constructor comes first.
namespace optional_rvalue_constructor {

struct Tagged {
  int n;
  Tagged() : n(1) {}
  Tagged(const Tagged&) : n(0) {}
  Tagged(Tagged&&) : n(7) {}
  Tagged& operator=(const Tagged&) = default;
  Tagged& operator=(Tagged&&) = default;
};

int construct_from_rvalue_ok() {
  Tagged t;
  std::optional<Tagged> o(std::move(t));
  if (o->n != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int emplace_rvalue_ok() {
  Tagged t;
  std::optional<Tagged> o;
  o.emplace(std::move(t));
  if (o->n != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int assign_rvalue_to_empty_ok() {
  Tagged t;
  std::optional<Tagged> o;
  o = std::move(t);
  if (o->n != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int construct_from_lvalue_ok() {
  Tagged t;
  std::optional<Tagged> o(t);
  if (o->n != 0) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int emplace_rvalue_moved_bad() {
  Tagged t;
  std::optional<Tagged> o;
  o.emplace(std::move(t));
  if (o->n == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

struct MoveNulls {
  int* p;
  explicit MoveNulls(int* q) : p(q) {}
  MoveNulls(const MoveNulls& other) : p(other.p) {}
  MoveNulls(MoveNulls&&) : p(nullptr) {}
};

int construct_from_rvalue_move_nulls_bad() {
  int x = 0;
  MoveNulls m(&x);
  std::optional<MoveNulls> o(std::move(m));
  return *o->p;
}

int construct_from_lvalue_copy_keeps_ok() {
  int x = 0;
  MoveNulls m(&x);
  std::optional<MoveNulls> o(m);
  m.p = nullptr;
  return *o->p;
}

struct CopyOnly {
  int* p;
  explicit CopyOnly(int* q) : p(q) {}
  CopyOnly(const CopyOnly&) : p(nullptr) {}
};

int emplace_rvalue_falls_back_to_copy_bad() {
  int x = 0;
  CopyOnly c(&x);
  std::optional<CopyOnly> o;
  o.emplace(std::move(c));
  return *o->p;
}

struct Argument {};

struct Marker {};

// A non-const lvalue reference cannot bind an rvalue: the const one is
// selected.
struct ConstOrMutable {
  int tag;
  explicit ConstOrMutable(const Argument&) : tag(7) {}
  explicit ConstOrMutable(Argument&) : tag(0) {}
};

int emplace_rvalue_skips_mutable_reference_bad() {
  Argument a;
  std::optional<ConstOrMutable> o;
  o.emplace(std::move(a));
  if (o->tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int emplace_rvalue_skips_mutable_reference_ok() {
  Argument a;
  std::optional<ConstOrMutable> o;
  o.emplace(std::move(a));
  if (o->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// Each argument binds on its own: a const reference and a by-value parameter.
struct ConstRefAndByValue {
  int* p;
  ConstRefAndByValue(const Argument&, Marker) : p(nullptr) {}
};

int emplace_two_rvalues_bad() {
  Argument a;
  Marker m;
  std::optional<ConstRefAndByValue> o;
  o.emplace(std::move(a), std::move(m));
  return *o->p;
}

// A volatile rvalue binds only a reference to a volatile object, whatever the
// order of declaration.
struct VolatileFirst {
  int tag;
  explicit VolatileFirst(const volatile Argument&&) : tag(7) {}
  explicit VolatileFirst(Argument&&) : tag(0) {}
};

struct VolatileLast {
  int tag;
  explicit VolatileLast(Argument&&) : tag(0) {}
  explicit VolatileLast(const volatile Argument&&) : tag(7) {}
};

int emplace_volatile_rvalue_bad() {
  volatile Argument a;
  std::optional<VolatileFirst> o;
  o.emplace(std::move(a));
  if (o->tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int emplace_volatile_rvalue_ok() {
  volatile Argument a;
  std::optional<VolatileFirst> o;
  o.emplace(std::move(a));
  if (o->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int emplace_volatile_rvalue_declared_last_bad() {
  volatile Argument a;
  std::optional<VolatileLast> o;
  o.emplace(std::move(a));
  if (o->tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int emplace_volatile_rvalue_declared_last_ok() {
  volatile Argument a;
  std::optional<VolatileLast> o;
  o.emplace(std::move(a));
  if (o->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// Two copy constructors: an rvalue binds only the const one.
struct CopiesConstFirst {
  int tag;
  CopiesConstFirst() : tag(1) {}
  CopiesConstFirst(const CopiesConstFirst&) : tag(7) {}
  CopiesConstFirst(CopiesConstFirst&) : tag(5) {}
};

struct CopiesConstLast {
  int tag;
  CopiesConstLast() : tag(1) {}
  CopiesConstLast(CopiesConstLast&) : tag(5) {}
  CopiesConstLast(const CopiesConstLast&) : tag(7) {}
};

int construct_from_rvalue_two_copies_bad() {
  CopiesConstFirst t;
  std::optional<CopiesConstFirst> o(std::move(t));
  if (o->tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int construct_from_rvalue_two_copies_ok() {
  CopiesConstFirst t;
  std::optional<CopiesConstFirst> o(std::move(t));
  if (o->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int construct_from_rvalue_two_copies_declared_last_ok() {
  CopiesConstLast t;
  std::optional<CopiesConstLast> o(std::move(t));
  if (o->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// A class parameter taken by value is initialized from an object of its class
// whatever its cv-qualifiers, here by a constructor taking a volatile object.
struct VolatileCopyable {
  VolatileCopyable() {}
  VolatileCopyable(volatile VolatileCopyable&) {}
};

struct TakesByValue {
  int* p;
  explicit TakesByValue(VolatileCopyable) : p(nullptr) {}
};

int emplace_volatile_by_value_bad() {
  volatile VolatileCopyable arg;
  std::optional<TakesByValue> o;
  o.emplace(arg);
  return *o->p;
}

} // namespace optional_rvalue_constructor
