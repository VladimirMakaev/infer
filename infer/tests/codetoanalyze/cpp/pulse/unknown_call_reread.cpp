/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <functional>

// A method that reads a field after its own call to a function with no summary
// returns whatever that call left there: for the caller, the field and the
// returned value are both the new contents, not the old ones.

namespace unknown_call_reread {

struct Header {
  int ref;
};

struct Buf {
  Header* d;
  int* ptr;
  long size;
  Buf() : d(nullptr), ptr(nullptr), size(0) {}
  bool needs_detach() const { return !d || d->ref > 1; }
  void reallocate_and_grow(long n); // no summary
  void detach() {
    if (needs_detach())
      reallocate_and_grow(0);
  }
};

struct Seq {
  Buf b;
  int* begin() {
    b.detach();
    return b.ptr;
  }
  int* end() {
    b.detach();
    return b.ptr + b.size;
  }
  int* data() { return b.ptr; }
  int* ptr_then_detach() {
    int* p = b.ptr;
    b.detach();
    return p;
  }
};

// begin() and end() both read [b] after the call that may have grown it
void empty_range_for_ok() {
  Seq s;
  for (int& x : s)
    x = 1;
}

// controls: no call in between, and a value read before the call, are the
// constructor's null
int data_of_empty_bad() {
  Seq s;
  return *s.data();
}

int read_before_unknown_call_bad() {
  Seq s;
  return *s.ptr_then_detach();
}


// the callee's facts about a value it read after its own unknown call are
// about the new contents too: what it checked, computed or guaranteed

struct Box {
  int* p;
};
void refresh(Box* b); // no summary

int* fetch_checked(Box& b) {
  refresh(&b);
  int* q = b.p;
  if (q == nullptr) {
    return q;
  }
  return q;
}

int* fetch_or_abort(Box& b) {
  refresh(&b);
  if (b.p == nullptr)
    __builtin_abort();
  return b.p;
}

// the callee returns what it read on its own null branch
void null_branch_returned_bad() {
  Box b{nullptr};
  int* r = fetch_checked(b);
  *r = 1;
}

// the call may set [b.p], so the callee returns
void continues_after_abort_check_bad() {
  Box b{nullptr};
  fetch_or_abort(b);
  int* n = nullptr;
  *n = 1;
}

void guaranteed_nonnull_ok() {
  int cell = 0;
  Box b{&cell};
  int* r = fetch_or_abort(b);
  if (r == nullptr) {
    int* p = nullptr;
    *p = 1;
  }
}

struct Foo {
  int v;
};

struct Holder {
  Foo* foo;
  void sync(); // no summary
};

Foo g_fallback{0};

Foo* ensure(Holder& h) {
  h.sync();
  if (h.foo == nullptr)
    h.foo = &g_fallback;
  return h.foo;
}

int lazy_init_result_used_ok() {
  Foo existing{1};
  Holder h{&existing};
  Foo* f = ensure(h);
  int dummy = 0;
  int* q = nullptr;
  if (f != nullptr)
    q = &dummy;
  return *q;
}

int use_lazy_init_result(Holder& h) {
  Foo* f = ensure(h);
  int dummy = 0;
  int* q = nullptr;
  if (f != nullptr)
    q = &dummy;
  return *q;
}

void lazy_init_result_used_in_callee_ok() {
  Foo existing{1};
  Holder h{&existing};
  use_lazy_init_result(h);
}

struct Vec {
  int* ptr;
  long size;
  void grow(); // no summary
};

long size_plus_one(Vec& v) {
  v.grow();
  return v.size + 1;
}

int* end_of(Vec& v) {
  v.grow();
  return v.ptr + v.size;
}

bool is_empty(Vec& v) {
  v.grow();
  return v.size == 0;
}

long nonzero_size(Vec& v) {
  v.grow();
  if (v.size == 0)
    __builtin_abort();
  return v.size;
}

long size_or_zero(Vec& v) {
  v.grow();
  if (v.size != 0)
    return v.size;
  return v.size;
}

int* plus_one(Box& b) {
  refresh(&b);
  return b.p + 1;
}

void size_plus_one_agrees_ok() {
  Vec v{nullptr, 0};
  long n = size_plus_one(v);
  if (n != v.size + 1) {
    int* p = nullptr;
    *p = 1;
  }
}

int g_buf[8];

void end_agrees_with_fields_ok() {
  Vec v{g_buf, 8};
  int* e = end_of(v);
  if (e != v.ptr + v.size) {
    int* p = nullptr;
    *p = 1;
  }
}

void empty_agrees_with_size_ok() {
  Vec v{nullptr, 0};
  bool e = is_empty(v);
  if (e != (v.size == 0)) {
    int* p = nullptr;
    *p = 1;
  }
}

void plus_one_agrees_ok() {
  int cells[2] = {0, 0};
  Box b{cells};
  int* r = plus_one(b);
  if (r != b.p + 1) {
    int* p = nullptr;
    *p = 1;
  }
}

void guaranteed_nonzero_ok() {
  Vec v{nullptr, 7};
  long n = nonzero_size(v);
  if (n == 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// [grow] may leave the size 0, whatever it was before
void new_size_may_be_zero_bad() {
  Vec v{nullptr, 7};
  long n = size_or_zero(v);
  if (n == 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// a requirement other than taint stays on the new contents, as in one procedure
void consume_const(const int* p) __attribute__((nonnull)); // no summary

void pass_reread(Box& b) {
  refresh(&b);
  consume_const(b.p);
}

void forward_reread(Box& b) { pass_reread(b); }

void nonnull_after_unknown_call_ok() {
  Box b{nullptr};
  pass_reread(b);
}

void nonnull_two_calls_down_ok() {
  Box b{nullptr};
  forward_reread(b);
}

// an unknown std::function taking a const reference records the call without
// changing the object: what the callee reads is the caller's value
int* get_after_callback(Box& b, const std::function<void(const Box&)>& f) {
  f(b);
  return b.p;
}

void returned_after_const_callback_bad(
    const std::function<void(const Box&)>& f) {
  Box b{nullptr};
  int* x = get_after_callback(b, f);
  *x = 1;
}

struct Widget {
  int* p;
  std::function<void(const Widget&)> on_read;
  int* get() {
    on_read(*this);
    return p;
  }
};

void member_callback_then_read_bad(Widget& w) {
  w.p = nullptr;
  int* x = w.get();
  *x = 1;
}

// what the callee stores is the new contents as well
void copy_reread(Box& b, int** out) {
  refresh(&b);
  *out = b.p;
}

void copied_after_unknown_call_ok() {
  Box b{nullptr};
  int* o = nullptr;
  copy_reread(b, &o);
  *o = 1;
}

// the read elements of an array agree with the caller's
struct Arr {
  int* d;
  long n;
  void grow(); // no summary
};

int first(Arr& a) {
  a.grow();
  return *a.d;
}

int at(Arr& a, long i) {
  a.grow();
  return a.d[i];
}

long get_index(); // no summary

void deref_reread_agrees_ok() {
  int buf[4] = {5, 5, 5, 5};
  Arr a{buf, 4};
  int v = first(a);
  int w = *a.d;
  if (v != w) {
    int* p = nullptr;
    *p = 1;
  }
}

void index_reread_agrees_ok() {
  int buf[4] = {5, 5, 5, 5};
  Arr a{buf, 4};
  long i = get_index();
  int v = at(a, i);
  int w = a.d[i];
  if (v != w) {
    int* p = nullptr;
    *p = 1;
  }
}

// a value the callee acts on keeps the old contents: it wrote through it,
// or deleted it or what it points to

struct Out {
  int* dst;
};
void prepare(Out* o); // no summary

void store_zero(Out& o) {
  prepare(&o);
  *o.dst = 0;
}

void write_through_then_zero_bad() {
  int x = 1;
  Out o{&x};
  store_zero(o);
  if (x == 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// a second unknown call may change what the re-read pointer points to
void consume(int* p); // no summary

int peek_then_consume(Box& b) {
  refresh(&b);
  int v = *b.p;
  consume(b.p);
  return v;
}

void consumed_after_reread_bad() {
  int x = 1;
  Box b{&x};
  peek_then_consume(b);
  if (x == 2) {
    int* p = nullptr;
    *p = 1;
  }
}

// FN: [prepare] may point [o.dst] elsewhere and leave [x] alone, but the write
// is applied to the old contents of [o.dst]
void FN_write_through_then_one_bad() {
  int x = 1;
  Out o{&x};
  store_zero(o);
  if (x == 1) {
    int* p = nullptr;
    *p = 1;
  }
}

struct Inner {
  int v;
};

struct Node {
  Inner* inner;
};

struct NodeBox {
  Node* p;
};
void refresh_node(NodeBox* b); // no summary

void delete_reread(NodeBox& b) {
  refresh_node(&b);
  delete b.p;
}

void delete_reread_inner(NodeBox& b) {
  refresh_node(&b);
  delete b.p->inner;
}

void use_after_callee_delete_bad() {
  Node* n = new Node{nullptr};
  NodeBox b{n};
  delete_reread(b);
  n->inner = nullptr;
}

int use_after_callee_delete_inner_bad() {
  Inner* in = new Inner{1};
  Node n{in};
  NodeBox b{&n};
  delete_reread_inner(b);
  return in->v;
}

} // namespace unknown_call_reread
