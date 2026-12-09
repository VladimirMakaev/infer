/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Pulse uses a heuristic for calls to unknown functions: when it does not havoc
// any argument of the call (a const method, or only scalar or pointer-to-const
// arguments), two calls with the same arguments are assumed to return the same
// value. Nothing in the language guarantees that. Releasing the value forgets
// the assumption, so one object per loop iteration or a new call after the
// release are fine, but a real second release of an accessor's result is then
// missed (FN_get_delete_twice_bad). Two results obtained before the first
// release are still one object to Pulse, so releasing both is reported. That
// is a known limitation: the same assumption keeps accessor results equal,
// which the true positives below need.

extern "C" void free(void* p);

namespace unknown_factory_results {

struct Obj {
  int v;
  Obj* next;
};

// No callee has a body. Contracts:
// - factories (clone, create, make_obj, make_default, copy_obj): every call
//   returns a new object allocated with scalar new, distinct from every other
//   live object, with all fields initialized; the caller owns it and releases
//   it with delete; copy_obj reads *src only when src is not null;
// - dup_cstr: every call returns a new buffer allocated with malloc, distinct
//   from every other live one; the caller owns it and releases it with free;
//   it reads its argument only when that is not null;
// - get, a stable accessor: for a given receiver it holds one object,
//   allocated with scalar new, live and initialized until the caller deletes
//   it, which the caller may do once; get returns that same pointer on every
//   call, also after the delete, and never reads or writes the object, so
//   fields the caller wrote keep their values;
// - no callee writes or releases memory it did not allocate in that call.
struct Proto {
  virtual Obj* clone() const = 0; // factory
  virtual Obj* get() const = 0; // stable accessor
  virtual Obj* create() = 0; // factory, non-const
};

Obj* make_obj(int kind); // factory
Obj* make_default(); // factory
Obj* copy_obj(const Obj* src); // factory
char* dup_cstr(const char* s); // buffer factory

void FP_clone_twice_delete_ok(const Proto& p) {
  Obj* a = p.clone();
  Obj* b = p.clone();
  delete a;
  delete b;
}

int FP_clone_twice_delete_one_use_other_ok(const Proto& p) {
  Obj* a = p.clone();
  Obj* b = p.clone();
  delete a;
  int v = b->v;
  delete b;
  return v;
}

void FP_make_twice_delete_ok() {
  Obj* a = make_obj(1);
  Obj* b = make_obj(1);
  delete a;
  delete b;
}

void FP_make_default_twice_delete_ok() {
  Obj* a = make_default();
  Obj* b = make_default();
  delete a;
  delete b;
}

void FP_copy_twice_delete_ok(const Obj* src) {
  Obj* a = copy_obj(src);
  Obj* b = copy_obj(src);
  delete a;
  delete b;
}

void FP_dup_twice_free_ok(const char* s) {
  char* a = dup_cstr(s);
  char* b = dup_cstr(s);
  free(a);
  free(b);
}

// the same limitation without a release: the write through b is seen as a
// write through a
void FP_clone_twice_write_ok(const Proto& p) {
  Obj* a = p.clone();
  Obj* b = p.clone();
  a->v = 1;
  b->v = 2;
  if (a->v == 2) {
    int* q = nullptr;
    *q = 0;
  }
  delete a;
  delete b;
}

void clone_in_loop_ok(const Proto& p, int n) {
  for (int i = 0; i < n; i++) {
    Obj* a = p.clone();
    a->v = i;
    delete a;
  }
}

int clone_delete_then_clone_use_ok(const Proto& p) {
  Obj* a = p.clone();
  delete a;
  Obj* b = p.clone();
  int v = b->v;
  delete b;
  return v;
}

void create_twice_delete_ok(Proto* p) {
  Obj* a = p->create();
  Obj* b = p->create();
  delete a;
  delete b;
}

void clone_delete_twice_bad(const Proto& p) {
  Obj* a = p.clone();
  delete a;
  delete a;
}

int clone_use_after_delete_bad(const Proto& p) {
  Obj* a = p.clone();
  delete a;
  return a->v;
}

void dup_free_twice_bad(const char* s) {
  char* a = dup_cstr(s);
  free(a);
  free(a);
}

// the same trace as FP_clone_twice_delete_ok, but get() returns one object:
// a real double delete
void get_twice_delete_twice_bad(const Proto& p) {
  Obj* a = p.get();
  Obj* b = p.get();
  delete a;
  delete b;
}

// needs the two get() results to be the same object
int get_store_null_then_deref_bad(const Proto& p) {
  p.get()->next = nullptr;
  return p.get()->next->v;
}

// the delete forgets that get() returned this object, so the second call
// gives a fresh one
void FN_get_delete_twice_bad(const Proto& p) {
  delete p.get();
  delete p.get();
}

} // namespace unknown_factory_results
