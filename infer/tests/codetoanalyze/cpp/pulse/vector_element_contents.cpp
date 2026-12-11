/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <utility>
#include <vector>

namespace vector_element_contents {

// A trivially copyable element. push_back and emplace_back used to leave the
// new element with no contents at all, so the pointer it was given was lost.
struct Info {
  int* p;
};

struct Holder {
  std::vector<Info> v;
};

void push_local(Holder& h) {
  int x = 0;
  h.v.push_back(Info{&x});
}

int caller_push_local_bad() {
  Holder h;
  push_local(h);
  return *h.v[0].p;
}

void emplace_local(Holder& h) {
  int x = 0;
  h.v.emplace_back(Info{&x});
}

int caller_emplace_local_bad() {
  Holder h;
  emplace_local(h);
  return *h.v[0].p;
}

void push_moved_local(Holder& h) {
  int x = 0;
  Info i{&x};
  h.v.push_back(std::move(i));
}

int caller_push_moved_local_bad() {
  Holder h;
  push_moved_local(h);
  return *h.v[0].p;
}

void push_lvalue_local(Holder& h) {
  int x = 0;
  Info i{&x};
  h.v.push_back(i);
}

int caller_push_lvalue_local_bad() {
  Holder h;
  push_lvalue_local(h);
  return *h.v[0].p;
}

int caller_push_lvalue_local_back_bad() {
  Holder h;
  push_lvalue_local(h);
  return *h.v.back().p;
}

int push_null_then_read_bad() {
  std::vector<Info> v;
  v.push_back(Info{nullptr});
  return *v[0].p;
}

void push_null(Holder& h) { h.v.push_back(Info{nullptr}); }

int caller_push_null_bad() {
  Holder h;
  push_null(h);
  return *h.v[0].p;
}

// a record nested by value is copied field by field as well
struct Outer {
  int n;
  Info info;
};

void push_nested_local(std::vector<Outer>& v) {
  int x = 0;
  v.push_back(Outer{1, Info{&x}});
}

int caller_push_nested_local_bad() {
  std::vector<Outer> v;
  push_nested_local(v);
  return *v[0].info.p;
}

// the pointer is valid wherever it is read
int g;

void push_static(Holder& h) { h.v.push_back(Info{&g}); }

int caller_push_static_ok() {
  Holder h;
  push_static(h);
  return *h.v[0].p;
}

void push_heap(Holder& h) { h.v.push_back(Info{new int(0)}); }

int caller_push_heap_ok() {
  Holder h;
  push_heap(h);
  int r = *h.v[0].p;
  delete h.v[0].p;
  return r;
}

int caller_push_own_local_ok() {
  int y = 0;
  Holder h;
  h.v.push_back(Info{&y});
  return *h.v[0].p;
}

int push_local_local_container_ok() {
  int x = 0;
  std::vector<Info> v;
  v.push_back(Info{&x});
  return *v[0].p;
}

// the pushed null is overwritten before it is read
int overwrite_index_after_push_null_ok() {
  int y = 0;
  std::vector<Info> v;
  v.push_back(Info{nullptr});
  v[0].p = &y;
  return *v[0].p;
}

int overwrite_back_after_push_null_ok() {
  int y = 0;
  std::vector<Info> v;
  v.push_back(Info{nullptr});
  v.back() = Info{&y};
  return *v[0].p;
}

int overwrite_range_after_push_null_ok() {
  int y = 0;
  std::vector<Info> v;
  v.push_back(Info{nullptr});
  for (Info& i : v) {
    i.p = &y;
  }
  return *v[0].p;
}

int overwrite_iterator_loop_after_push_null_ok() {
  int y = 0;
  std::vector<Info> v;
  v.push_back(Info{nullptr});
  v.push_back(Info{nullptr});
  for (auto it = v.begin(); it != v.end(); ++it) {
    it->p = &y;
  }
  return *v[1].p;
}

// FP: these writes go through an iterator, which points to another cell than
// the one that operator[] and back() read, so the pushed null is still read.
// Elements of type int* or with a destructor are reported the same way.
int FP_overwrite_begin_after_push_null_ok() {
  int y = 0;
  std::vector<Info> v;
  v.push_back(Info{nullptr});
  v.begin()->p = &y;
  return *v[0].p;
}

int FP_overwrite_named_iterator_after_push_null_ok() {
  int y = 0;
  std::vector<Info> v;
  v.push_back(Info{nullptr});
  auto it = v.begin();
  it->p = &y;
  return *v[0].p;
}

int FP_overwrite_end_after_push_null_ok(std::vector<Info>& v) {
  int y = 0;
  v.push_back(Info{nullptr});
  (v.end() - 1)->p = &y;
  return *v.back().p;
}

int FP_overwrite_range_param_after_push_null_ok(std::vector<Info>& v) {
  int y = 0;
  v.push_back(Info{nullptr});
  for (Info& i : v) {
    i.p = &y;
  }
  return *v.back().p;
}

void set_first(std::vector<Info>& v, int* q) { v.begin()->p = q; }

int FP_overwrite_in_callee_after_push_null_ok() {
  int y = 0;
  std::vector<Info> v;
  v.push_back(Info{nullptr});
  set_first(v, &y);
  return *v[0].p;
}

// a scalar element already kept its value: unchanged
struct PtrHolder {
  std::vector<int*> v;
};

void push_local_ptr(PtrHolder& h) {
  int x = 0;
  h.v.push_back(&x);
}

int caller_push_local_ptr_bad() {
  PtrHolder h;
  push_local_ptr(h);
  return *h.v[0];
}

} // namespace vector_element_contents
