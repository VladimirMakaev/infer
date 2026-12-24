/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>

// Known false positive. In `(c = w.lock()) != nullptr && c->blob()` the right
// operand of `&&` runs only when the assigned `c` is not null, yet Pulse keeps
// the null that `weak_ptr::lock()` may return and reports `c->blob()`. The same
// test after a separate assignment is silent, and so are the assignment in the
// condition from an unknown function and the raw pointer form. A shared_ptr
// assigned null must keep reporting.

namespace assign_in_condition_guard {

struct C {
  int* blob();
};

std::shared_ptr<C> make();
C* make_raw();

int FP_weak_lock_assigned_in_condition_ok(std::weak_ptr<C>& w) {
  std::shared_ptr<C> c;
  int* b;
  if ((c = w.lock()) != nullptr && (b = c->blob()) != nullptr) {
    return *b;
  }
  return 0;
}

int weak_lock_assigned_before_condition_ok(std::weak_ptr<C>& w) {
  std::shared_ptr<C> c = w.lock();
  if (c != nullptr) {
    int* b = c->blob();
    if (b != nullptr) {
      return *b;
    }
  }
  return 0;
}

int unknown_assigned_in_condition_ok() {
  std::shared_ptr<C> c;
  int* b;
  if ((c = make()) != nullptr && (b = c->blob()) != nullptr) {
    return *b;
  }
  return 0;
}

int raw_assigned_in_condition_ok() {
  C* c;
  int* b;
  if ((c = make_raw()) != nullptr && (b = c->blob()) != nullptr) {
    return *b;
  }
  return 0;
}

int assigned_null_bad() {
  std::shared_ptr<C> c;
  if ((c = nullptr) == nullptr) {
    return *c->blob();
  }
  return 0;
}

} // namespace assign_in_condition_guard
