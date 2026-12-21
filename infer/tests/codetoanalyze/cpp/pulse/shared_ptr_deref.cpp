/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>

namespace shared_ptr {

struct X {
  int field;
  int get() { return field; }
  void set(int value) { field = value; }
};

int empty_ptr_access() {
  std::shared_ptr<int> x;
  int* p = x.get(); // no dereference
  if (p) {
    return 1;
  }
  return 0;
}

int empty_ptr_deref_bad() {
  std::shared_ptr<int> x;
  return *x;
}

int nullptr_ptr_deref_bad() {
  std::shared_ptr<int> x(nullptr);
  return *x;
}

int shared_ptr_create_use_ok() {
  std::shared_ptr<X> x(new X());
  return x->get();
}

int empty_ptr_field_deref_bad() {
  std::shared_ptr<X> x;
  return x.get()->field;
}

int empty_ptr_field_deref2_bad() {
  std::shared_ptr<X> x;
  return x->field;
}

int empty_ptr_method_deref_bad() {
  std::shared_ptr<X> x;
  return x->get();
}

int reset_ptr_null_deref0_bad() {
  std::shared_ptr<int> x(new int);
  x.reset();
  return *x;
}

int reset_ptr_null_deref1_bad() {
  std::shared_ptr<int> x(new int);
  x.reset(new int);
  x.reset();
  return *x;
}

int reset_ptr_deref_ok() {
  std::shared_ptr<int> x;
  x.reset(new int);
  return *x;
}

int reset_ptr_deref2_ok() {
  std::shared_ptr<int> x;
  x.reset();
  x.reset(new int);
  return *x;
}

int shared_ptr_copy_null_deref_bad() {
  std::shared_ptr<int> p1;
  std::shared_ptr<int> p2 = p1;
  return *p2;
}

int shared_ptr_assign_null_deref_bad() {
  std::shared_ptr<int> p1(new int);
  std::shared_ptr<int> p2;
  p1 = p2;
  return *p1;
}

int shared_ptr_copy_deref_ok() {
  std::shared_ptr<int> p1(new int);
  std::shared_ptr<int> p2 = p1;
  return *p2;
}

int shared_ptr_assign_deref_ok() {
  std::shared_ptr<int> p1(new int);
  std::shared_ptr<int> p2;
  p2 = p1;
  p1.reset();
  return *p2;
}

int shared_ptr_move_null_deref_bad() {
  std::shared_ptr<int> p1(new int);
  std::shared_ptr<int> p2 = std::move(p1);
  return *p1;
}

// assigning a pointer to itself leaves it as it was: still null here
int shared_ptr_self_copy_assign_null_deref_bad() {
  std::shared_ptr<int> p;
  p = p;
  return *p;
}

int shared_ptr_self_move_assign_null_deref_bad() {
  std::shared_ptr<int> p;
  p = std::move(p);
  return *p;
}

int shared_ptr_self_copy_assign_then_reset_null_deref_bad() {
  std::shared_ptr<int> p(new int);
  p = p;
  p.reset();
  return *p;
}

int shared_ptr_self_copy_assign_deref_ok() {
  std::shared_ptr<int> p(new int);
  p = p;
  return *p;
}

int shared_ptr_self_move_assign_deref_ok() {
  std::shared_ptr<int> p(new int);
  p = std::move(p);
  return *p;
}

// whether or not [a] and [b] are one object, [a] is null after the assignment
int shared_ptr_assign_maybe_self_null_deref_bad(std::shared_ptr<int>& a,
                                                std::shared_ptr<int>& b) {
  b.reset();
  a = b;
  return *a;
}

int ERROR_shared_ptr_check_null_ok() {
  std::shared_ptr<int> p;
  if (p == nullptr)
    return 1;
  return *p;
}

int shared_ptr_check_notnull_ok() {
  std::shared_ptr<int> p;
  if (p != nullptr)
    return *p;
  return 1;
}

int shared_ptr_check_null2_ok(std::shared_ptr<int> p) {
  if (p == nullptr)
    return 1;
  return *p;
}

void on_null();

int deref_after_compared_to_nullptr_bad(const std::shared_ptr<X>& p) {
  if (p == nullptr) {
    on_null();
  }
  return p->field;
}

int deref_after_negated_bad(const std::shared_ptr<X>& p) {
  if (!p) {
    on_null();
  }
  return p->field;
}

int deref_if_not_equal_to_nullptr_ok(const std::shared_ptr<X>& p) {
  if (nullptr != p) {
    return p->field;
  }
  return 0;
}

int null_pointer_in_null_branch_bad(const std::shared_ptr<X>& p, X* x) {
  if (!p) {
    x = nullptr;
  }
  return x->field;
}

int empty_shared_ptr_in_null_branch_bad(const std::shared_ptr<X>& p) {
  if (p) {
    return 0;
  }
  std::shared_ptr<X> q;
  return q->field;
}

} // namespace shared_ptr
