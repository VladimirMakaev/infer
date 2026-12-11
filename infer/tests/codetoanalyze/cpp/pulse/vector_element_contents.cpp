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

// An iterator or data() reaches another cell than the one operator[] and back()
// read, so once one is taken from the vector the pushed contents are forgotten:
// they may have been overwritten through it.
int overwrite_begin_after_push_null_ok() {
  int y = 0;
  std::vector<Info> v;
  v.push_back(Info{nullptr});
  v.begin()->p = &y;
  return *v[0].p;
}

int overwrite_named_iterator_after_push_null_ok() {
  int y = 0;
  std::vector<Info> v;
  v.push_back(Info{nullptr});
  auto it = v.begin();
  it->p = &y;
  return *v[0].p;
}

int overwrite_end_after_push_null_ok(std::vector<Info>& v) {
  int y = 0;
  v.push_back(Info{nullptr});
  (v.end() - 1)->p = &y;
  return *v.back().p;
}

int overwrite_range_param_after_push_null_ok(std::vector<Info>& v) {
  int y = 0;
  v.push_back(Info{nullptr});
  for (Info& i : v) {
    i.p = &y;
  }
  return *v.back().p;
}

void set_first(std::vector<Info>& v, int* q) { v.begin()->p = q; }

int overwrite_in_callee_after_push_null_ok() {
  int y = 0;
  std::vector<Info> v;
  v.push_back(Info{nullptr});
  set_first(v, &y);
  return *v[0].p;
}

int overwrite_data_after_push_null_ok() {
  std::vector<Info> v;
  v.push_back(Info{nullptr});
  v.data()->p = &g;
  return *v[0].p;
}

// the same writes followed by a branch on the field: the branch that runs has
// a real bug, so neither branch may be pruned by the pushed contents
int iterator_overwrite_to_nonnull_then_branch_bad() {
  std::vector<Info> v;
  v.push_back(Info{nullptr});
  v.begin()->p = &g;
  if (v[0].p) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int iterator_overwrite_to_null_then_branch_bad() {
  std::vector<Info> v;
  v.push_back(Info{&g});
  v.begin()->p = nullptr;
  if (!v[0].p) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int iterator_overwrite_then_branch_leak_bad() {
  std::vector<Info> v;
  v.push_back(Info{nullptr});
  v.begin()->p = &g;
  if (v[0].p) {
    return *(new int(42));
  }
  return 0;
}

int data_overwrite_to_nonnull_then_branch_bad() {
  std::vector<Info> v;
  v.push_back(Info{nullptr});
  v.data()->p = &g;
  if (v[0].p) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int callee_iterator_overwrite_then_branch_bad() {
  std::vector<Info> v;
  v.push_back(Info{nullptr});
  set_first(v, &g);
  if (v[0].p) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

void set_all_in_loop(std::vector<Info>& v) {
  for (Info& i : v) {
    i.p = &g;
  }
}

int callee_loop_overwrite_second_then_branch_bad() {
  std::vector<Info> v;
  v.push_back(Info{nullptr});
  v.push_back(Info{nullptr});
  set_all_in_loop(v);
  if (v[1].p) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// an iterator taken before a push that does not reallocate can write the new
// element
int iterator_before_push_overwrites_new_element_then_branch_bad() {
  std::vector<Info> v;
  v.reserve(2);
  v.push_back(Info{&g});
  auto it = v.begin();
  v.push_back(Info{nullptr});
  (it + 1)->p = &g;
  if (v[1].p) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// shrinking destroys the element; growing again value-initializes a new one,
// whose pointer is null
int resize_regrow_then_branch_bad() {
  std::vector<Info> v;
  v.reserve(2);
  v.push_back(Info{&g});
  v.resize(0);
  v.resize(1);
  if (!v[0].p) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// what is written through operator[] after an iterator was taken is still known
int index_write_after_iterator_write_bad() {
  std::vector<Info> v;
  v.push_back(Info{&g});
  auto it = v.begin();
  it->p = &g;
  v[0].p = nullptr;
  return *v[0].p;
}

// a push that reallocates gives the element new storage, which no iterator
// points into: its contents are kept
int push_into_new_storage_after_iteration_bad() {
  std::vector<Info> v;
  for (auto it = v.begin(); it != v.end(); ++it) {
  }
  v.push_back(Info{nullptr});
  return *v.back().p;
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
