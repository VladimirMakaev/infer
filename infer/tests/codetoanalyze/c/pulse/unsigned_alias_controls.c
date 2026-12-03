/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <stddef.h>

/* MUST-REPORT: a corresponding unsigned view is a permitted alias of int. */
int unsigned_alias_negative_bad(int s) {
  int* p = NULL;
  if (s < 0) {
    unsigned* u = (unsigned*)&s;
    if (*u != 0)
      return *p;
  }
  return 0;
}

/* MUST-REPORT: reading the unsigned view must not constrain the signed source. */
int unsigned_alias_then_signed_test_bad(int s) {
  int* p = NULL;
  unsigned* u = (unsigned*)&s;
  if (*u == 7u)
    return 0;
  if (s < 0)
    return *p;
  return 0;
}

/* MUST-REPORT: the declaration does not justify constraining a written signed source. */
int signed_source_stored_through_unsigned_alias_bad(int s) {
  int* p = NULL;
  unsigned u = 0;
  *(int*)&u = s;
  if (u == 7u)
    return 0;
  if (s < 0)
    return *p;
  return 0;
}

struct SignedCell {
  int value;
};

/* MUST-REPORT: a field's type comes from its owning declaration, not the pointer view. */
int unsigned_alias_of_signed_field_bad(int s) {
  int* p = NULL;
  struct SignedCell cell = {s};
  unsigned* u = (unsigned*)&cell.value;
  if (*u == 7u)
    return 0;
  if (cell.value < 0)
    return *p;
  return 0;
}

int fresh_unsigned_pointee_and_one_vs_mod_two_ok(unsigned* value) {
  int* p = NULL;
  unsigned u = *value;
  if ((u & 1u) != (u % 2u))
    return *p;
  return 0;
}
