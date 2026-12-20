/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <functional>
#include <vector>

// A callee that writes a std::vector through a pointer or a reference
// parameter writes the size that the vector's own name reads in the caller,
// when the caller constructed the vector, the size there is current, and the
// size the callee writes is the same on every path through it and follows
// from literals.

void fill_two(std::vector<int>* out) {
  out->push_back(1);
  out->push_back(2);
}

void fill_two_by_reference(std::vector<int>& out) {
  out.push_back(1);
  out.push_back(2);
}

void resize_to_three(std::vector<int>& out) { out.resize(3); }

void shrink_to_one(std::vector<int>* out) { out->resize(1); }

void fill_two_through_helper(std::vector<int>& out) { fill_two(&out); }

int pointer_out_param_Good() {
  std::vector<int> r;
  fill_two(&r);
  return r[1];
}

int pointer_out_param_Bad() {
  std::vector<int> r;
  fill_two(&r);
  return r[2];
}

int reference_out_param_Good() {
  std::vector<int> r;
  fill_two_by_reference(r);
  return r[1];
}

int reference_out_param_Bad() {
  std::vector<int> r;
  fill_two_by_reference(r);
  return r[2];
}

int presized_out_param_Good() {
  std::vector<int> r(1);
  fill_two(&r);
  return r[2];
}

int presized_out_param_Bad() {
  std::vector<int> r(1);
  fill_two(&r);
  return r[3];
}

int resized_out_param_Good() {
  std::vector<int> r;
  resize_to_three(r);
  return r[2];
}

int resized_out_param_Bad() {
  std::vector<int> r;
  resize_to_three(r);
  return r[3];
}

int shrunk_out_param_Good() {
  std::vector<int> r(5);
  shrink_to_one(&r);
  return r[0];
}

int shrunk_out_param_Bad() {
  std::vector<int> r(5);
  shrink_to_one(&r);
  return r[1];
}

int nested_out_param_Good() {
  std::vector<int> r;
  fill_two_through_helper(r);
  return r[1];
}

int nested_out_param_Bad() {
  std::vector<int> r;
  fill_two_through_helper(r);
  return r[2];
}

struct Holder {
  std::vector<int> v;
};

// The storage of the elements of a member is allocated in the constructor of
// the class, a callee, which gives the same storage to every object it builds:
// a write through a pointer to the member is not applied to it.
int FP_member_out_param_Good() {
  Holder h;
  fill_two(&h.v);
  return h.v[1];
}

int member_out_param_Bad() {
  Holder h;
  fill_two(&h.v);
  return h.v[2];
}

int fill_one_member_keeps_other_Bad() {
  Holder h1;
  Holder h2;
  fill_two(&h1.v);
  return h2.v[0];
}

// A write through a local reference or pointer is not applied to the size
// that the vector's name reads.
int FP_write_through_reference_Good() {
  std::vector<int> v;
  std::vector<int>& alias = v;
  alias.push_back(1);
  return v[0];
}

int write_through_reference_Bad() {
  std::vector<int> v;
  std::vector<int>& alias = v;
  alias.push_back(1);
  return v[1];
}

int FP_write_through_pointer_Good() {
  std::vector<int> v;
  std::vector<int>* p = &v;
  p->resize(2);
  return v[1];
}

int write_through_pointer_Bad() {
  std::vector<int> v;
  std::vector<int>* p = &v;
  p->resize(2);
  return v[2];
}

// The write is not applied to a vector that may be one of several: here the
// receiver is either vector, so x keeps its size.
int write_through_one_of_two_Bad(bool b) {
  std::vector<int> x(1);
  std::vector<int> y(1);
  std::vector<int>& r = b ? x : y;
  r.resize(5);
  return x[1];
}

// one location stands for both elements of the array
int write_through_one_of_several_Good() {
  std::vector<int>* v =
      new std::vector<int>[2] { std::vector<int>(1), std::vector<int>(1) };
  v[0].resize(5);
  int n = v[0][1];
  delete[] v;
  return n;
}

void grow_then_shrink(std::vector<int>& first, std::vector<int>& second) {
  first.resize(8);
  second.resize(1);
}

void grow_then_shrink_reverse(std::vector<int>& first,
                              std::vector<int>& second) {
  second.resize(8);
  first.resize(1);
}

// The writes of a callee through two parameters that are the same vector are
// not applied: the vector keeps the size it had.
int same_vector_twice_Bad() {
  std::vector<int> v(1);
  grow_then_shrink(v, v);
  return v[4];
}

int same_vector_twice_reverse_Bad() {
  std::vector<int> v(1);
  grow_then_shrink_reverse(v, v);
  return v[4];
}

int two_vectors_Good() {
  std::vector<int> a(1);
  std::vector<int> b(1);
  grow_then_shrink(a, b);
  return a[4];
}

int two_vectors_Bad() {
  std::vector<int> a(1);
  std::vector<int> b(1);
  grow_then_shrink(a, b);
  return b[4];
}

void grow_to_eight(std::vector<int>& out) { out.resize(8); }

// The write of a callee through a parameter that may be either of two vectors
// is applied to neither.
int write_either_in_callee_Good(bool select) {
  std::vector<int> a(8);
  std::vector<int> b(8);
  shrink_to_one(select ? &a : &b);
  return select ? b[4] : a[4];
}

int write_either_in_callee_Bad(bool select) {
  std::vector<int> a(1);
  std::vector<int> b(1);
  grow_to_eight(select ? a : b);
  return select ? b[4] : a[4];
}

void shrink_either(std::vector<int>& a, std::vector<int>& b, bool select) {
  shrink_to_one(select ? &a : &b);
}

int write_either_in_nested_callee_Good(bool select) {
  std::vector<int> a(8);
  std::vector<int> b(8);
  shrink_either(a, b, select);
  return select ? b[4] : a[4];
}

void unknown_vector(std::vector<int>& v);

void clear_vector(std::vector<int>& v) { v.clear(); }

// A size that an unmodelled member such as clear may have changed is not the
// base of a later write, in the procedure or in a callee.
int push_after_clear_Bad() {
  std::vector<int> v(1);
  v.clear();
  std::vector<int>& alias = v;
  alias.push_back(1);
  return v[1];
}

int push_after_callee_clear_Bad() {
  std::vector<int> v(1);
  clear_vector(v);
  std::vector<int>& alias = v;
  alias.push_back(1);
  return v[1];
}

int fill_after_clear_Bad() {
  std::vector<int> v(1);
  v.clear();
  fill_two(&v);
  return v[2];
}

int fill_after_callee_clear_Bad() {
  std::vector<int> v(1);
  clear_vector(v);
  fill_two(&v);
  return v[2];
}

void resize_then_unknown(std::vector<int>* out) {
  out->resize(0);
  unknown_vector(*out);
}

// An unknown callee after the write: the caller keeps the size it knew, as
// after any unknown callee that receives a vector that is not empty.
int unknown_after_callee_write() {
  std::vector<int> r(5);
  resize_then_unknown(&r);
  return r[0];
}

void push_one(std::vector<int>* p) { p->push_back(0); }

void clear_indirect(std::vector<int>** p) { (*p)->clear(); }

struct VectorBox {
  std::vector<int>* p;
};

void clear_field(VectorBox* b) { b->p->clear(); }

void clear_one(std::vector<int>* p) { p->clear(); }

using VectorCallback = void (*)(std::vector<int>*);

void call_indirect(VectorCallback cb, std::vector<int>** p) { cb(*p); }

struct Clearer {
  virtual void run(std::vector<int>*) {}
};

struct ReallyClearer : Clearer {
  void run(std::vector<int>* p) override { p->clear(); }
};

struct ScopeClear {
  std::vector<int>* v;
  ~ScopeClear() { v->clear(); }
};

void clear_then_push_indirect(std::vector<int>* p) {
  clear_indirect(&p);
  p->push_back(0);
}

// A callee that may change the vector in a way the models do not follow,
// through a pointer to a pointer, a field, a function pointer, an overriding
// method, a capture or a destructor, leaves the size stale.
int alias_push_after_clear_indirect_Bad() {
  std::vector<int> v(1);
  std::vector<int>* p = &v;
  clear_indirect(&p);
  p->push_back(0);
  return v[1];
}

int push_after_clear_indirect_Bad() {
  std::vector<int> v(1);
  std::vector<int>* p = &v;
  clear_indirect(&p);
  push_one(&v);
  return v[1];
}

int push_after_clear_field_Bad() {
  std::vector<int> v(1);
  VectorBox b{&v};
  clear_field(&b);
  push_one(&v);
  return v[1];
}

int alias_push_after_callback_Bad() {
  std::vector<int> v(1);
  std::vector<int>* p = &v;
  call_indirect(clear_one, &p);
  p->push_back(0);
  return v[1];
}

int push_after_callback_Bad() {
  std::vector<int> v(1);
  std::vector<int>* p = &v;
  call_indirect(clear_one, &p);
  push_one(&v);
  return v[1];
}

int alias_push_after_virtual_Bad() {
  std::vector<int> v(1);
  std::vector<int>* p = &v;
  ReallyClearer c;
  Clearer& base = c;
  base.run(&v);
  p->push_back(0);
  return v[1];
}

int push_after_virtual_Bad() {
  std::vector<int> v(1);
  ReallyClearer c;
  Clearer& base = c;
  base.run(&v);
  push_one(&v);
  return v[1];
}

int push_after_lambda_Bad() {
  std::vector<int> v(1);
  std::vector<int>* p = &v;
  auto clear = [p] { p->clear(); };
  clear();
  push_one(&v);
  return v[1];
}

int push_after_destructor_Bad() {
  std::vector<int> v(1);
  { ScopeClear c{&v}; }
  push_one(&v);
  return v[1];
}

int push_after_nested_indirect_Bad() {
  std::vector<int> v(1);
  clear_then_push_indirect(&v);
  return v[1];
}

template <typename F>
void call_closure(F f) {
  f();
}

int push_after_closure_call_Bad() {
  std::vector<int> v(1);
  call_closure([&v] { v.clear(); });
  push_one(&v);
  return v[1];
}

// a closure kept in a std::function may run after it is made
int push_after_function_object_Bad() {
  std::vector<int> v(1);
  std::function<void()> clear = [&v] { v.clear(); };
  clear();
  push_one(&v);
  return v[1];
}

void insert_count(std::vector<int>* p, std::size_t n) {
  p->insert(p->begin(), n, 0);
}

// A size computed from a size that may be stale does not make it current.
int resize_to_stale_size_Bad() {
  std::vector<int> v(1);
  v.clear();
  v.resize(v.size());
  std::vector<int>* p = &v;
  p->push_back(0);
  return v[1];
}

int resize_to_stale_size_then_push_Bad() {
  std::vector<int> v(1);
  v.clear();
  v.resize(v.size());
  push_one(&v);
  return v[1];
}

int alias_resize_to_stale_size_Bad() {
  std::vector<int> v(1);
  std::vector<int>* p = &v;
  v.clear();
  p->resize(v.size() * 8);
  return v[4];
}

int alias_insert_stale_count_Bad() {
  std::vector<int> count(1);
  count.clear();
  std::vector<int> v(1);
  std::vector<int>* p = &v;
  p->insert(p->begin(), count.size(), 0);
  return v[1];
}

int callee_insert_stale_count_Bad() {
  std::vector<int> count(1);
  count.clear();
  std::vector<int> v(1);
  insert_count(&v, count.size());
  return v[1];
}

// literal sizes and counts keep the size current
int literal_resize_then_fill_Good() {
  std::vector<int> v(1);
  v.resize(3);
  fill_two(&v);
  return v[4];
}

int literal_resize_then_fill_Bad() {
  std::vector<int> v(1);
  v.resize(3);
  fill_two(&v);
  return v[5];
}

int literal_count_then_fill_Good() {
  std::vector<int> v;
  v.insert(v.begin(), 2, 0);
  fill_two(&v);
  return v[3];
}

int literal_count_then_fill_Bad() {
  std::vector<int> v;
  v.insert(v.begin(), 2, 0);
  fill_two(&v);
  return v[4];
}

void maybe_shrink(std::vector<int>* p, bool b) {
  if (b) {
    p->resize(1);
  }
}

void maybe_grow(std::vector<int>& v, bool b) {
  if (b) {
    v.resize(8);
  }
}

// A size that the callee writes on some paths only is not applied: the
// caller keeps the size it had.
int maybe_shrink_not_taken_Good() {
  std::vector<int> v(8);
  maybe_shrink(&v, false);
  return v[4];
}

int maybe_grow_not_taken_Bad() {
  std::vector<int> v(1);
  maybe_grow(v, false);
  return v[4];
}

// the guard is not applied when the summary is imported
int FN_maybe_shrink_taken_Bad() {
  std::vector<int> v(8);
  maybe_shrink(&v, true);
  return v[4];
}

int FP_maybe_grow_taken_Good() {
  std::vector<int> v(1);
  maybe_grow(v, true);
  return v[4];
}

int grow_unconditionally_Good() {
  std::vector<int> v(1);
  grow_to_eight(v);
  return v[4];
}

int grow_unconditionally_Bad() {
  std::vector<int> v(1);
  grow_to_eight(v);
  return v[8];
}

// Reads through a pointer or a reference do not see the size the vector's
// name reads, so a size that an unmodelled member may have changed is not
// trusted through them.
int read_alias_after_clear_Bad() {
  std::vector<int> v(4);
  std::vector<int>& alias = v;
  v.clear();
  int a[1]{};
  if (alias.size() == 0) {
    return a[1];
  }
  return a[0];
}

int read_alias_after_unknown_Bad() {
  std::vector<int> v(4);
  std::vector<int>& alias = v;
  unknown_vector(v);
  int a[1]{};
  if (alias.size() == 0) {
    return a[1];
  }
  return a[0];
}

int read_alias_after_assignment_Bad() {
  std::vector<int> v(4);
  std::vector<int>& alias = v;
  v = std::vector<int>();
  int a[1]{};
  if (alias.size() == 0) {
    return a[1];
  }
  return a[0];
}

// a read through a reference has an unknown size
int FN_read_through_reference_Bad() {
  std::vector<int> v(2);
  std::vector<int>& alias = v;
  return alias[2];
}

int read_by_reference(const std::vector<int>& r, int i) { return r[i]; }

// the callee reads the vector through a reference
int FN_callee_reads_by_reference_Bad() {
  std::vector<int> v(2);
  return read_by_reference(v, 5);
}

// a vector on the heap is only read through a pointer
int FN_heap_out_param_Bad() {
  std::vector<int>* r = new std::vector<int>();
  fill_two(r);
  int x = (*r)[2];
  delete r;
  return x;
}

int array_default_Bad() {
  std::vector<int> arr[2];
  return arr[1][0];
}
