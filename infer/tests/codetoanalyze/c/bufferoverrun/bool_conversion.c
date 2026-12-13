/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A conversion to _Bool is the value of its operand in this analysis: callee
// writes, stores through several possible targets and aliased arguments are
// taken into account as for that operand.

struct bool_counter {
  unsigned n;
};

static _Bool read_and_write(const struct bool_counter* read,
                            struct bool_counter* write) {
  unsigned old = read->n;
  write->n = 5;
  return old;
}

void aliased_formals_Bad(void) {
  int array[5];
  struct bool_counter c = {0};
  if (!read_and_write(&c, &c)) {
    array[c.n] = 0;
  }
}

void disjoint_formals_Good(void) {
  int array[5];
  struct bool_counter c = {1};
  struct bool_counter other = {0};
  if (!read_and_write(&c, &other)) {
    array[other.n] = 0;
  }
}

static _Bool has_count(const struct bool_counter* c) { return c->n; }

void may_alias_store_Bad(int choose) {
  int array[5];
  struct bool_counter c = {0};
  struct bool_counter other = {0};
  unsigned* target = choose ? &c.n : &other.n;
  if (has_count(&c) != (*target = 5, 1)) {
    array[c.n] = 0;
  }
}

void loop_may_alias_store_Bad(int choose, unsigned iterations) {
  int array[5];
  struct bool_counter c, other;
  for (unsigned i = 0; i < iterations; ++i) {
    c.n = 0;
    other.n = 0;
    unsigned* target = choose ? &c.n : &other.n;
    if (has_count(&c) != (*target = 5, 1)) {
      array[c.n] = 0;
    }
  }
}

static _Bool nested_read_and_write(struct bool_counter* c) {
  return read_and_write(c, c);
}

void nested_aliased_formals_Bad(void) {
  int array[5];
  struct bool_counter c = {0};
  if (!nested_read_and_write(&c)) {
    array[c.n] = 0;
  }
}

static void set_count(struct bool_counter* c) { c->n = 5; }

void setter_after_test_Bad(void) {
  int array[5];
  struct bool_counter c;
  if ((c.n = 0, has_count(&c)) != (set_count(&c), 1)) {
    array[c.n] = 0;
  }
}

static int read_only(const struct bool_counter* c) {
  if (!c->n) {
    return 3;
  }
  return 4;
}

void reader_between_Good(int x) {
  int array[5];
  struct bool_counter c;
  c.n = x ? 0 : 5;
  if (has_count(&c) == (read_only(&c), 1)) {
    array[c.n - 1] = 0;
  }
}

// a conversion written in the source before the conversion to _Bool is kept:
// (unsigned)-1 is UINT_MAX

void explicit_unsigned_conversion_Bad(void) {
  int a[2] = {0, 0};
  int n = -1;
  _Bool b = (unsigned)n;
  if (b > 0) {
    a[2] = 1;
  }
}

void explicit_unsigned_conversion_Good(void) {
  int a[2] = {0, 0};
  int n = -1;
  _Bool b = (unsigned)n;
  if (b <= 0) {
    a[2] = 1;
  }
}

// this analysis takes a _Bool converted from an integer as that integer, here
// 2, so its index is out of bounds and its comparison with 1 is false

void FP_bool_index_Good(void) {
  int a[2] = {0, 0};
  int n = 2;
  _Bool b = n;
  a[b] = 1;
}

void FN_bool_compared_to_one_Bad(void) {
  int a[2] = {0, 0};
  int n = 2;
  _Bool b = n;
  if (b == 1) {
    a[2] = 1;
  }
}
