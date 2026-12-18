/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Each pass defines procedures of its own: the list of either fits, the merged list does not. It
// used to be stored empty, which left every procedure of this file out of the analysis; the list
// the first pass stored is kept instead.

#ifdef SECOND_PASS
#define PROCEDURE(n) \
  void second_pass_procedure_with_a_name_long_enough_to_fill_the_list_##n(void) {}
#else
#define PROCEDURE(n) \
  void first_pass_procedure_with_a_name_long_enough_to_fill_the_list_##n(void) {}
#endif
#define TEN(n)    \
  PROCEDURE(n##0) \
  PROCEDURE(n##1) \
  PROCEDURE(n##2) \
  PROCEDURE(n##3) \
  PROCEDURE(n##4) \
  PROCEDURE(n##5) \
  PROCEDURE(n##6) \
  PROCEDURE(n##7) \
  PROCEDURE(n##8) \
  PROCEDURE(n##9)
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
HUNDRED(1)
HUNDRED(2)
HUNDRED(3)
HUNDRED(4)
HUNDRED(5)
HUNDRED(6)
HUNDRED(7)
HUNDRED(8)
HUNDRED(9)
HUNDRED(10)

#ifdef SECOND_PASS
// the procedures of the second pass are stored, but not in the list kept, so not analysed
void FN_second_pass_null_dereference_bad(void) {
  int* p = 0;
  *p = 42;
}
#else
void first_pass_null_dereference_bad(void) {
  int* p = 0;
  *p = 42;
}
#endif
