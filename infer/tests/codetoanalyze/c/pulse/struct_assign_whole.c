/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>
#include <stdlib.h>
#include <string.h>

/* A struct assigned as a whole from a call gets the fields of the value assigned. */

struct whole_result {
  int code;
  int* ptr;
};

struct whole_result make_result(int code, int* ptr) {
  struct whole_result r;
  r.code = code;
  r.ptr = ptr;
  return r;
}

struct whole_result unknown_result(void);

struct whole_result wrap_result(int code) { return make_result(code, NULL); }

static int global;

int assign_from_call_ok(void) {
  struct whole_result r;
  r = make_result(1, &global);
  return r.code + *r.ptr;
}

int assign_from_unknown_call_ok(void) {
  struct whole_result r;
  r = unknown_result();
  return r.code;
}

int assign_from_wrapper_ok(void) {
  struct whole_result r;
  r = wrap_result(2);
  return r.code;
}

int assign_through_function_pointer_ok(struct whole_result (*f)(void)) {
  struct whole_result r;
  r = f();
  return r.code;
}

void set_result(struct whole_result* out) { *out = make_result(3, &global); }

int assign_through_out_parameter_ok(void) {
  struct whole_result r;
  set_result(&r);
  return r.code + *r.ptr;
}

int copied_value_prunes_ok(void) {
  struct whole_result r;
  int* p = NULL;
  r = make_result(0, &global);
  if (r.code != 0) {
    return *p;
  }
  return 0;
}

int copied_value_branch_bad(void) {
  struct whole_result r;
  int* p = NULL;
  r = make_result(1, &global);
  if (r.code != 0) {
    return *p;
  }
  return 0;
}

int copied_null_pointer_bad(void) {
  struct whole_result r;
  r = make_result(1, NULL);
  return *r.ptr;
}

int copy_keeps_alias_ok(void) {
  int x = 5;
  struct whole_result r;
  r = make_result(0, &x);
  *r.ptr = 7;
  return x == 7 ? 0 : *(int*)NULL;
}

int overwritten_by_second_assignment_bad(void) {
  struct whole_result r;
  r = make_result(0, &global);
  r = make_result(1, NULL);
  return *r.ptr;
}

int assign_in_loop_ok(int n) {
  struct whole_result r;
  int sum = 0;
  for (int i = 0; i < n; i++) {
    r = make_result(i, &global);
    sum += r.code;
  }
  return sum;
}

/* reported here: with flag == 0, `return r` copies the unset ptr */
struct whole_result partial_result_bad(int flag) {
  struct whole_result r;
  r.code = 1;
  if (flag) {
    r.ptr = NULL;
  }
  return r;
}

int null_from_partial_result_bad(void) {
  struct whole_result r;
  r = partial_result_bad(1);
  return *r.ptr;
}

int partial_result_code_ok(void) {
  struct whole_result r;
  r = partial_result_bad(0);
  return r.code;
}

/* Known limitations: a conditional, and the outer assignment of a chain, assign a value loaded
   from another struct; its fields are not copied, so the destination keeps the fields it had. A
   byte write into the source can stand for the whole object (see the memcpy cases below), so only
   a variable's fields are copied. */

struct whole_result null_result(void) { return (struct whole_result){1, NULL}; }

int FP_chained_assignment_ok(void) {
  struct whole_result x, y;
  x = y = make_result(1, &global);
  return x.code + y.code;
}

int chained_assignment_null_bad(void) {
  struct whole_result x, y;
  x = y = null_result();
  return *x.ptr;
}

int FN_chained_over_initialized_null_bad(void) {
  int n = 0;
  struct whole_result x = {0, &n}, y = {0, &n};
  x = y = null_result();
  return *x.ptr;
}

int FP_conditional_assignment_ok(int c) {
  struct whole_result r;
  r = c ? make_result(1, &global) : make_result(1, &global);
  if (r.code != 1) {
    return *(int*)NULL;
  }
  return 0;
}

int conditional_assignment_null_bad(int c) {
  struct whole_result r;
  r = c ? null_result() : null_result();
  return *r.ptr;
}

/* reported once, where the conditional copies the unset field */
int conditional_copies_uninitialized_field_bad(int c) {
  struct whole_result a, r;
  a.code = 1;
  r = c ? a : a;
  return *r.ptr;
}

/* nested structs, arrays, unions and bit-fields */

struct whole_inner {
  int a;
  int b;
};

struct whole_outer {
  struct whole_inner in;
  int arr[3];
};

struct whole_outer make_outer(void) { return (struct whole_outer){{4, 5}, {6, 7, 8}}; }

int nested_and_array_ok(void) {
  struct whole_outer o;
  int* p = NULL;
  o = make_outer();
  if (o.in.a != 4 || o.arr[2] != 8) {
    return *p;
  }
  return 0;
}

int nested_and_array_bad(void) {
  struct whole_outer o;
  int* p = NULL;
  o = make_outer();
  if (o.in.a == 4 && o.arr[2] == 8) {
    return *p;
  }
  return 0;
}

union whole_number {
  int i;
  float f;
};

union whole_number make_number(int i) {
  union whole_number u;
  u.i = i;
  return u;
}

int union_assignment_ok(void) {
  union whole_number u;
  int* p = NULL;
  u = make_number(4);
  if (u.i != 4) {
    return *p;
  }
  return 0;
}

struct whole_bits {
  unsigned code : 3;
  signed other : 4;
};

struct whole_bits make_bits(void) { return (struct whole_bits){3, -4}; }

int bit_fields_ok(void) {
  struct whole_bits r;
  int* p = NULL;
  r = make_bits();
  if (r.code != 3 || r.other != -4) {
    return *p;
  }
  return 0;
}

struct whole_flexible {
  int n;
  int tail[];
};

struct whole_flexible make_flexible(void) { return (struct whole_flexible){7}; }

int flexible_array_head_ok(void) {
  struct whole_flexible f;
  int* p = NULL;
  f = make_flexible();
  if (f.n != 7) {
    return *p;
  }
  return 0;
}

/* a call that modifies the destination through a pointer argument */

struct whole_pair {
  int code;
  int other;
};

struct whole_pair from_pointer(struct whole_pair* r) {
  ++r->code;
  return (struct whole_pair){r->code + 1, r->other};
}

int destination_passed_to_callee_ok(void) {
  struct whole_pair r = {3, 77};
  int* p = NULL;
  r = from_pointer(&r);
  if (r.code != 5 || r.other != 77) {
    return *p;
  }
  return 0;
}

int destination_passed_to_callee_bad(void) {
  struct whole_pair r = {3, 77};
  int* p = NULL;
  r = from_pointer(&r);
  if (r.code == 5 && r.other == 77) {
    return *p;
  }
  return 0;
}

/* the destination is still accessed when there is nothing to copy (GNU empty struct) */

struct whole_empty {};

struct whole_empty make_empty(void) { return (struct whole_empty){}; }

void empty_struct_through_null_bad(void) {
  struct whole_empty* p = NULL;
  *p = make_empty();
}

/* a volatile destination keeps the store as it is, so its fields are not copied */
int FP_volatile_destination_ok(void) {
  volatile struct whole_result r;
  r = make_result(1, &global);
  return r.code;
}

int FP_volatile_pointee_destination_ok(volatile struct whole_result* r) {
  r->ptr = NULL;
  *r = make_result(1, &global);
  return *r->ptr;
}

/* a byte write shorter than the object leaves the pointer indeterminate */

int partial_memcpy_then_conditional_bad(int c) {
  struct whole_result src, dst;
  int one = 1;
  memcpy(&src, &one, sizeof one);
  dst = c ? src : src;
  return *dst.ptr;
}

int partial_memset_then_conditional_bad(int c) {
  struct whole_result src, dst;
  memset(&src, 0, offsetof(struct whole_result, ptr));
  dst = c ? src : src;
  return *dst.ptr;
}

int FP_partial_memcpy_pointer_written_ok(int c) {
  struct whole_result src, dst;
  int one = 1;
  memcpy(&src, &one, sizeof one);
  src.ptr = &global;
  dst = c ? src : src;
  return *dst.ptr;
}

int FP_partial_memset_pointer_written_ok(int c) {
  struct whole_result src, dst;
  memset(&src, 0, offsetof(struct whole_result, ptr));
  src.ptr = &global;
  dst = c ? src : src;
  return *dst.ptr;
}

/* Known false negative: the memcpy model counts the whole of [src] as written, so the callee's
   `return src` copies an initialized-looking pointer and the read through it is not reported. */
struct whole_result partial_memcpy_result(void) {
  struct whole_result src;
  int one = 1;
  memcpy(&src, &one, sizeof one);
  return src;
}

int FN_partial_memcpy_returned_bad(void) {
  struct whole_result dst;
  dst = partial_memcpy_result();
  return *dst.ptr;
}

/* a flexible array member is outside the assigned bytes, also when nested */

struct whole_flex_tail {
  int length;
  int* items[];
};

struct whole_flex_nest {
  int tag;
  struct whole_flex_tail tail;
};

struct whole_flex_nest external_flex_nest(void);

struct whole_flex_tail external_flex_tail(void);

int nested_flexible_array_kept_bad(struct whole_flex_nest* dst) {
  dst->tail.items[0] = NULL;
  *dst = external_flex_nest();
  return *dst->tail.items[0];
}

int flexible_array_kept_bad(struct whole_flex_tail* dst) {
  dst->items[0] = NULL;
  *dst = external_flex_tail();
  return *dst->items[0];
}

/* the copy is seen through aliases and in a callee's summary */

void overwrite_with_null(struct whole_result* out) { *out = make_result(1, NULL); }

int read_result_pointer(struct whole_result* r) { return *r->ptr; }

int overwrite_in_callee_bad(void) {
  struct whole_result r = {1, &global};
  overwrite_with_null(&r);
  return read_result_pointer(&r);
}

int overwrite_through_alias_ok(void) {
  struct whole_result r = {1, NULL};
  struct whole_result* alias = &r;
  *alias = make_result(1, &global);
  return read_result_pointer(&r);
}

struct whole_node {
  struct whole_node* self;
  int* ptr;
};

struct whole_node make_node(struct whole_node* self, int* ptr) {
  return (struct whole_node){self, ptr};
}

int self_pointer_bad(void) {
  struct whole_node n = {&n, &global};
  n = make_node(&n, NULL);
  return *n.self->ptr;
}

int self_pointer_ok(void) {
  struct whole_node n = {&n, NULL};
  n = make_node(&n, &global);
  return *n.self->ptr;
}
