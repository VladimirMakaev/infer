/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <assert.h>
#include <stdlib.h>

int dereference_bad() {
  int* p;
  return *p;
}

void self_assign_bad() {
  int x;
  x = x;
}

void use_and_mayinit(int, int*);

void call_to_use_and_mayinit_bad() {
  int x;
  use_and_mayinit(x, &x);
}

void malloc_good() {
  int* p = (int*)malloc(sizeof(int));
  if (p) {
    *p = 5;
    int x = *p;
  }
  free(p);
}

void malloc_bad() {
  int* p = (int*)malloc(sizeof(int));
  if (p) {
    int x = *p;
  }
  free(p);
}

void init_int_ref(int* p) { *p = 5; }

void interprocedural_init_in_callee_good() {
  int x;
  init_int_ref(&x);
  int y = x;
}

void nop(int* p) {}

void interprocedural_nop_in_callee_bad() {
  int x;
  nop(&x);
  int y = x;
}

void read_int_ref(int* p) { int x = *p; }

void interprocedural_read_in_callee_bad() {
  int x;
  read_int_ref(&x);
}

int* uninit() { return (int*)malloc(sizeof(int)); }

void interprocedural_uninit_in_callee_bad() {
  int* p = uninit();
  if (p) {
    int x = *p;
  }
  free(p);
}

struct uninit_s {
  int f1;
  int f2;
};

void get_field_address_good() {
  struct uninit_s* s = (struct uninit_s*)malloc(2 * sizeof(int));
  if (s) {
    int* p = &s->f1;
  }
  free(s);
}

void init_f1(struct uninit_s* p) { p->f1 = 5; }

void interprocedural_struct_good() {
  struct uninit_s s;
  init_f1(&s);
  int y = s.f1;
}

void interprocedural_struct_bad() {
  struct uninit_s s;
  init_f1(&s);
  int y = s.f2;
}

void malloc_array_good(int len) {
  char* o = (char*)malloc(len);
  if (o) {
    o[0] = 'a';
    char c = o[0];
  }
  free(o);
}

struct uninit_s unknown_struct();

struct uninit_s unknown_wrapper() { return unknown_struct(); }

void havoc_calling_unknown_struct_good() {
  struct uninit_s x = unknown_wrapper();
  int y = x.f1;
}

void malloc_array_bad_FN(int len) {
  char* o = (char*)malloc(len);
  if (o) {
    o[0] = 'a';
    char c = o[1];
  }
  free(o);
}

void local_array_good() {
  char o[10];
  o[0] = 'a';
  char c = o[0];
}

void local_array_bad() {
  char o[10];
  o[0] = 'a';
  char c = o[1];
}

struct uninit_nested {
  struct uninit_s g1;
  int g2;
};

void read_g1_f1(struct uninit_nested* x) { int y = x->g1.f1; }

void nested_struct_good() {
  struct uninit_nested x;
  x.g1.f1 = 42;
  read_g1_f1(&x);
}

void nested_struct_bad() {
  struct uninit_nested x;
  x.g1.f2 = 42;
  read_g1_f1(&x);
}

void init_ptr_zero(int* ptr, int i) {
  if (i != 0) {
    *ptr = 42;
  } else {
    *(ptr + i) = 42;
  }
}

void call_init_ptr_zero_good() {
  int x;
  init_ptr_zero(&x, 0);
  int y = x;
}

int uninit_if_zero_bad(int a) {
  int x;
  if (a == 0) {
    int y = x + 1;
    int z = 4;
    return z;
  }
  return 10;
}

void uninit_interproc_manifest_bad() {
  int x = uninit_if_zero_bad(0);
  if (x == 4) {
    int* p = NULL;
    *p = 42; // NPE to test that uninit didn't terminate the symbolic execution
  }
}

// another interprocedural test

void check_range(int range_var_valid, int* range_var) {
  if (range_var_valid) {
    *range_var = *range_var + 1;
  }

  assert(range_var_valid >= 0 && range_var_valid <= 1);
}

void check_range_wrapper(int range_var_valid, int* range_var) {
  check_range(range_var_valid, range_var);
}

void uninit_var_not_read_interproc_ok() {
  int range_var_valid = 0;
  int range_var;
  check_range_wrapper(range_var_valid, &range_var);
}

struct uninit_s global_uninit_s1;

struct uninit_s global_uninit_s2;

struct uninit_s init_by_conditional_exp(int b) {
  return b ? global_uninit_s1 : global_uninit_s2;
}

int call_init_by_conditionaql_exp_ok(int b) {
  struct uninit_s x = init_by_conditional_exp(b);
  return x.f1;
}

/** testing passing structs by value */

struct my_pair {
  int x;
  int y;
};

struct my_pair make_pair(int x, int y) {
  struct my_pair pair;
  pair.x = x;
  pair.y = y;
  return pair;
}

struct my_pair twice(int n) { return make_pair(n, n); }

int build_struct_after_var_init_ok() {
  struct my_pair p;
  p = twice(42);
  return p.x + p.y;
}

int build_struct_during_var_init_ok() {
  struct my_pair p = twice(42);
  return p.x + p.y;
}

struct my_pair init_only_x_bad(int x) {
  struct my_pair pair;
  pair.x = x;
  return pair;
}

int memset_init_ok() {
  struct my_pair pair;
  memset(&pair, '\0', sizeof(struct my_pair));
  return pair.x + pair.y;
}

struct my_pair* set_pair_to_zero(struct my_pair* pair) {
  return memset(pair, '\0', sizeof(struct my_pair));
}

int memset_wrapper_init_ok() {
  struct my_pair pair;
  set_pair_to_zero(&pair);
  return pair.x + pair.y;
}

void memset_wrapper_value_bad(struct my_pair* pair) {
  set_pair_to_zero(pair);
  if (pair->x == 0 && pair->y == 0) {
    int* p = NULL;
    *p = 42;
  }
}

/** /testing passing structs by value */

/** filling an object through a wrapper that takes a [void*] and a size */

void bzero(void* s, size_t n);

/* the size that reaches the model is a parameter, so it names no type */
void fill_bytes(void* p, size_t n) { memset(p, '\0', n); }

void zero_bytes(void* p, size_t n) { bzero(p, n); }

int memset_void_wrapper_init_ok() {
  struct my_pair pair;
  fill_bytes(&pair, sizeof(struct my_pair));
  return pair.x + pair.y;
}

int bzero_void_wrapper_init_ok() {
  struct my_pair pair;
  zero_bytes(&pair, sizeof(struct my_pair));
  return pair.x + pair.y;
}

/* nothing fills it: still reported */
int uninit_no_fill_bad() {
  struct my_pair pair;
  return pair.x + pair.y;
}

/* passing the address to a callee that writes nothing is not a fill: still reported */
void take_address(void* p, size_t n) { (void)n; }

int uninit_address_taken_bad() {
  struct my_pair pair;
  take_address(&pair, sizeof(struct my_pair));
  return pair.x + pair.y;
}

/* a fill the model cannot measure covers the whole object: the field past the bytes actually
   written is treated as written too. The same approximation is already made when the size is a
   [sizeof] smaller than the object, below. */
int FN_memset_void_wrapper_partial_bad() {
  struct my_pair pair;
  fill_bytes(&pair, sizeof(int));
  return pair.y;
}

int FN_memset_partial_bad() {
  struct my_pair pair;
  memset(&pair, '\0', sizeof(int));
  return pair.y;
}

/* A fill the model cannot measure gives the destination unknown contents, and the memory the
   old contents owned is then not reported as leaked - the same trade [memcpy] already makes
   through a wrapper, because the cells written may lie outside the bytes the call touched. */
struct holder {
  int* ptr;
};

int FN_memset_void_wrapper_leak_bad() {
  struct holder h;
  h.ptr = (int*)malloc(sizeof(int));
  fill_bytes(&h, sizeof(struct holder));
  return 0;
}

/* `p = f()` after the declaration copies the fields of the returned struct, also when f is only
   declared, as for a helper defined in another translation unit, where they are unknown. */
struct my_pair declared_only_pair(int n);

int assign_from_declared_only_call_ok() {
  struct my_pair p;
  p = declared_only_pair(42);
  return p.x;
}

/* The field init_only_x_bad leaves unset is reported once, where init_only_x_bad copies it into
   its result; the copy then counts as written, so the caller's read is not reported again, as for
   [struct my_pair p = init_only_x_bad(42);]. */
int FN_assign_from_call_leaving_field_unset_bad() {
  struct my_pair p;
  p = init_only_x_bad(42);
  return p.y;
}

int assign_from_call_leaving_field_unset_read_written_ok() {
  struct my_pair p;
  p = init_only_x_bad(42);
  return p.x;
}

/* Assigning a struct-valued call or conditional to a declared variable, then passing it by value */
static int sum_pair(struct my_pair p) { return p.x + p.y; }

int assign_call_then_pass_by_value_ok() {
  struct my_pair p;
  p = make_pair(1, 2);
  return sum_pair(p);
}

int assign_conditional_then_pass_by_value_ok(int c) {
  const struct my_pair fallback = {2, 3};
  struct my_pair p;
  p = c ? make_pair(1, 0) : fallback;
  return sum_pair(p);
}

int assign_in_branches_then_pass_by_value_ok(int c) {
  const struct my_pair fallback = {2, 3};
  struct my_pair p;
  if (c) {
    p = make_pair(1, 0);
  } else {
    p = fallback;
  }
  return sum_pair(p);
}

int init_conditional_then_pass_by_value_ok(int c) {
  const struct my_pair fallback = {2, 3};
  struct my_pair p = c ? make_pair(1, 0) : fallback;
  return sum_pair(p);
}

int pass_conditional_by_value_ok(int c) {
  const struct my_pair fallback = {2, 3};
  return sum_pair(c ? make_pair(1, 0) : fallback);
}

int uninit_pass_by_value_bad() {
  struct my_pair p;
  return sum_pair(p);
}

int assign_conditional_partly_init_bad(int c) {
  struct my_pair partial;
  partial.x = 1;
  struct my_pair p;
  p = c ? partial : make_pair(1, 2);
  return p.y;
}

struct pair_holder {
  struct my_pair pair;
  int z;
};

struct pair_holder make_holder() {
  struct pair_holder h;
  h.pair = make_pair(1, 2);
  h.z = 3;
  return h;
}

int assign_nested_struct_from_call_ok() {
  struct pair_holder h;
  h = make_holder();
  return h.pair.y + h.z;
}

/* Known false positive: the value of the inner assignment is not computed into a destination, so
   the outer assignment keeps the whole store, as for the right-hand sides below that designate an
   object, and `p.y` is reported as uninitialized. */
int FP_chained_assign_from_call_ok() {
  struct my_pair p, q;
  p = q = make_pair(1, 2);
  return p.y + q.y;
}

/* the call reads its argument after it starts writing its result: the left-hand side must not be
   written before the call returns */
static struct my_pair swap_pair(struct my_pair v) { return (struct my_pair){v.y, v.x}; }

int assign_call_reading_lhs_ok() {
  struct my_pair p = {0, 1};
  p = swap_pair(p);
  if (p.y != 0) {
    int* q = NULL;
    return *q;
  }
  return p.x;
}

int assign_call_reading_lhs_bad() {
  struct my_pair p = {0, 1};
  p = swap_pair(p);
  if (p.y == 0) {
    int* q = NULL;
    return *q;
  }
  return p.x;
}

/* an aggregate with no field to copy is still stored through the left-hand side */
struct empty {};

static struct empty make_empty() { return (struct empty){}; }

struct empty declared_only_empty();

void assign_empty_struct_through_null_bad() {
  struct empty* p = NULL;
  *p = make_empty();
}

void assign_declared_only_empty_struct_through_null_bad() {
  struct empty* p = NULL;
  *p = declared_only_empty();
}

/* A right-hand side that designates an object, such as a statement expression or a comma
   expression, keeps the whole store: the fields of the left-hand side are not written, so the
   value read from them is unknown. The left-hand side here changes that object after the
   right-hand side has been evaluated. */
static struct my_pair pair_src, pair_dst;

static struct my_pair* clobber_pair_src() {
  pair_src.x = 9;
  return &pair_dst;
}

int assign_stmt_expr_value_before_lhs_effect_bad() {
  pair_src = make_pair(0, 0);
  *clobber_pair_src() = ({
    pair_src = make_pair(1, 2);
    pair_src;
  });
  if (pair_dst.x == 1) {
    int* q = NULL;
    return *q;
  }
  return 0;
}

/* Known false positive: `pair_dst.x` is unknown after the whole store */
int FP_assign_stmt_expr_value_before_lhs_effect_ok() {
  pair_src = make_pair(0, 0);
  *clobber_pair_src() = ({
    pair_src = make_pair(1, 2);
    pair_src;
  });
  if (pair_dst.x == 9) {
    int* q = NULL;
    return *q;
  }
  return 0;
}

int assign_comma_value_before_lhs_effect_bad() {
  pair_src = make_pair(0, 0);
  *clobber_pair_src() = ((void)0, pair_src = make_pair(1, 2));
  if (pair_dst.x == 1) {
    int* q = NULL;
    return *q;
  }
  return 0;
}

int assign_stmt_expr_value_before_branching_lhs_effect_bad(int c) {
  pair_src = make_pair(0, 0);
  *(c ? clobber_pair_src() : clobber_pair_src()) = ({
    pair_src = make_pair(1, 2);
    pair_src;
  });
  if (pair_dst.x == 1) {
    int* q = NULL;
    return *q;
  }
  return 0;
}

/* the right-hand side is evaluated first, as in other assignments */
static int lookup_flag;

static struct my_pair lookup_dst;

static struct my_pair* lookup_pair() { return lookup_flag ? NULL : &lookup_dst; }

static struct my_pair make_pair_setting_flag() {
  lookup_flag = 1;
  return make_pair(1, 2);
}

void assign_call_rhs_before_lhs_bad() {
  lookup_flag = 0;
  *lookup_pair() = make_pair_setting_flag();
}

/* a discarded comma operand does not supply the value, also in a conditional branch; the comma
   expression keeps the whole store, as above */
static struct my_pair comma_dst;

int assign_comma_discarded_call_bad() {
  struct my_pair value = {1, 2};
  comma_dst = (make_pair(9, 2), value);
  if (comma_dst.x == 1) {
    int* q = NULL;
    return *q;
  }
  return 0;
}

/* Known false positive: `comma_dst.x` is unknown after the whole store */
int FP_assign_comma_discarded_call_ok() {
  struct my_pair value = {1, 2};
  comma_dst = (make_pair(9, 2), value);
  if (comma_dst.x == 9) {
    int* q = NULL;
    return *q;
  }
  return 0;
}

int assign_conditional_comma_branch_bad() {
  volatile int c = 1;
  struct my_pair value = {1, 2};
  comma_dst = c ? (make_pair(9, 2), value) : make_pair(8, 2);
  if (comma_dst.x == 1) {
    int* q = NULL;
    return *q;
  }
  return 0;
}

/* Known false positive: `comma_dst.x` is unknown after the whole store */
int FP_assign_conditional_comma_branch_ok() {
  volatile int c = 1;
  struct my_pair value = {1, 2};
  comma_dst = c ? (make_pair(9, 2), value) : make_pair(8, 2);
  if (comma_dst.x == 9) {
    int* q = NULL;
    return *q;
  }
  return 0;
}

/* copying a partly initialized object is allowed; only reading its unset field is not */
int assign_comma_partly_init_object_ok() {
  struct my_pair partial;
  struct my_pair* p = &partial;
  struct my_pair dst = {0, 0};
  p->x = 1;
  dst = ((void)0, *p);
  return dst.x;
}

/* a compound literal in a conditional branch is built in the destination, where the discarded
   operand of a comma in one of its initializers would write: the conditional keeps the whole
   store, as above */
static struct pair_holder holder_dst;

int assign_conditional_literal_comma_member_bad() {
  volatile int c = 1;
  struct my_pair value = {1, 2};
  holder_dst =
      c ? (struct pair_holder){.pair = (make_pair(9, 2), value), .z = 0} : make_holder();
  if (holder_dst.pair.x == 1) {
    int* q = NULL;
    return *q;
  }
  return 0;
}

/* Known false positive: `holder_dst.pair.x` is unknown after the whole store */
int FP_assign_conditional_literal_comma_member_ok() {
  volatile int c = 1;
  struct my_pair value = {1, 2};
  holder_dst =
      c ? (struct pair_holder){.pair = (make_pair(9, 2), value), .z = 0} : make_holder();
  if (holder_dst.pair.x == 9) {
    int* q = NULL;
    return *q;
  }
  return 0;
}
