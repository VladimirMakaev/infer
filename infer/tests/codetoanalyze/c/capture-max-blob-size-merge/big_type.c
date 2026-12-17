/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Each pass defines a big type of its own: the type environment of either fits, the merged one
// does not. It used to be stored empty, which hid the fields of `struct S` from the analysis. The
// type environment of the second pass is stored instead: the procedures of both passes see the
// layout of `struct S` of the second pass, as they do when the merge fits, the newest definition
// of a type winning.

#ifdef SECOND_PASS
#define FIELD(n) int second_field_with_a_name_long_enough_to_fill_the_type_environment_##n;
#else
#define FIELD(n) int first_field_with_a_name_long_enough_to_fill_the_type_environment_##n;
#endif
#define TEN(n) \
  FIELD(n##0)  \
  FIELD(n##1)  \
  FIELD(n##2)  \
  FIELD(n##3)  \
  FIELD(n##4)  \
  FIELD(n##5)  \
  FIELD(n##6)  \
  FIELD(n##7)  \
  FIELD(n##8)  \
  FIELD(n##9)
#define HUNDRED(n) \
  TEN(n##0)        \
  TEN(n##1)        \
  TEN(n##2)        \
  TEN(n##3)        \
  TEN(n##4)        \
  TEN(n##5)        \
  TEN(n##6)        \
  TEN(n##7)        \
  TEN(n##8)        \
  TEN(n##9)
#define THOUSAND \
  HUNDRED(1)     \
  HUNDRED(2)     \
  HUNDRED(3)     \
  HUNDRED(4)     \
  HUNDRED(5)     \
  HUNDRED(6)     \
  HUNDRED(7)     \
  HUNDRED(8)     \
  HUNDRED(9)     \
  HUNDRED(10)

#ifdef SECOND_PASS
struct BigSecond {
  THOUSAND
};

int read_big_second_ok(struct BigSecond* big) {
  return big->second_field_with_a_name_long_enough_to_fill_the_type_environment_100;
}

struct S {
  int added_in_second_pass;
  int kept;
};

// every field of the new layout is written before it is read
int second_pass_copy_ok(void) {
  struct S s;
  s.added_in_second_pass = 1;
  s.kept = 2;
  struct S t = s;
  return t.added_in_second_pass + t.kept;
}

int second_pass_read_added_uninitialized_bad(void) {
  struct S s;
  s.kept = 2;
  return s.added_in_second_pass;
}

void second_pass_null_dereference_bad(void) {
  int* p = 0;
  *p = 42;
}
#else
struct BigFirst {
  THOUSAND
};

int read_big_first_ok(struct BigFirst* big) {
  return big->first_field_with_a_name_long_enough_to_fill_the_type_environment_100;
}

struct S {
  int kept;
};

// analysed with the layout of the second pass, in which `struct S` has a field this code does not
// know of
int first_pass_copy_ok(void) {
  struct S s;
  s.kept = 1;
  struct S t = s;
  return t.kept;
}

int first_pass_read_uninitialized_bad(void) {
  struct S s;
  return s.kept;
}
#endif
