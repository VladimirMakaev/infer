/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Pulse uses a heuristic for calls to unknown functions: when it does not havoc
// any argument (only scalar or pointer-to-const arguments), two calls with the
// same arguments are assumed to return the same value until that value is
// released. Two results obtained before the first release are therefore one
// allocation to Pulse: a known limitation, see also
// FP_close_two_unknown_descriptors_ok in file_descriptor.c.

void free(void* p);

struct S {
  int v;
  struct S* next;
};

// No callee has a body. Contracts:
// - s_new and xdup, allocators: every call returns a new allocation from
//   malloc, distinct from every other live one (s_new's with all fields
//   initialized); the caller owns it and releases it with free; xdup reads its
//   argument only when that is not null;
// - s_global, a stable accessor: returns the same pointer on every call, to
//   one live, initialized object that it never reads or writes, so fields the
//   caller wrote keep their values;
// - no callee writes or releases memory it did not allocate in that call.
struct S* s_new(int kind); // allocator
char* xdup(const char* s); // allocator
struct S* s_global(void); // stable accessor

void FP_s_new_twice_free_ok(void) {
  struct S* a = s_new(1);
  struct S* b = s_new(1);
  free(a);
  free(b);
}

void FP_xdup_twice_free_ok(const char* s) {
  char* a = xdup(s);
  char* b = xdup(s);
  free(a);
  free(b);
}

void s_new_in_loop_ok(int n) {
  for (int i = 0; i < n; i++) {
    struct S* a = s_new(1);
    a->v = i;
    free(a);
  }
}

void s_new_free_twice_bad(void) {
  struct S* a = s_new(1);
  free(a);
  free(a);
}

// needs the two s_global() results to be the same object
int s_global_store_null_then_deref_bad(void) {
  s_global()->next = 0;
  return s_global()->next->v;
}
