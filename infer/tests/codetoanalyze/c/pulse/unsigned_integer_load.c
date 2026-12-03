/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <limits.h>
#include <stddef.h>

// Reading an unsigned parameter supplies the bound needed to relate & and %.
int unsigned_and_one_vs_mod_two_ok(unsigned x) {
  int* p = NULL;
  if ((x & 1u) == 0 && x % 2u == 1)
    return *p;
  return 0;
}

// The same relation is not proved for a signed value whose sign is unknown.
int FP_signed_and_one_vs_mod_two_ok(int x) {
  int* p = NULL;
  if ((x & 1) == 0 && x % 2 == 1)
    return *p;
  return 0;
}

// Non-negative does not mean positive: the conversion really wraps to zero.
int unsigned_wrap_zero_bad(void) {
  unsigned wrapped = (unsigned)((unsigned long long)UINT_MAX + 1ULL);
  int value = 42;
  int* p = wrapped == 0 ? NULL : &value;
  return *p;
}

// Reading the converted value must not make the original signed value nonnegative.
int negative_copied_to_unsigned_bad(int s) {
  int* p = NULL;
  if (s < 0) {
    unsigned u = s;
    if (u != 0)
      return *p;
  }
  return 0;
}

int unsigned_copy_then_signed_test_bad(int s) {
  int* p = NULL;
  unsigned u = s;
  if (u == 7u)
    return 0;
  if (s < 0)
    return *p;
  return 0;
}

static int read_unsigned(unsigned u) { return u != 0; }

int negative_unsigned_call_argument_bad(int s) {
  int* p = NULL;
  if (s < 0 && read_unsigned(s))
    return *p;
  return 0;
}

struct UnsignedField {
  unsigned value;
};

int negative_unsigned_field_bad(int s) {
  struct UnsignedField field = {s};
  int* p = NULL;
  if (field.value != 0 && s < 0)
    return *p;
  return 0;
}

// A conversion whose source range fits exactly must retain its equality.
int in_range_unsigned_conversion_ok(int s) {
  int* p = NULL;
  if (s >= 0 && s <= 100) {
    unsigned u = s;
    if ((int)u != s)
      return *p;
  }
  return 0;
}

// Narrowing can produce zero even when the signed source is positive.
int unsigned_narrowing_zero_bad(int s) {
  int* p = NULL;
  if (s == UCHAR_MAX + 1) {
    unsigned char u = s;
    if (u == 0)
      return *p;
  }
  return 0;
}

int unsigned_cast_preserves_negative_source_bad(int s) {
  int* p = NULL;
  if (s == -3) {
    unsigned u = s;
    if (u == UINT_MAX - 2 && s < 0)
      return *p;
  }
  return 0;
}

// Equal conversions are equal; unrelated converted values must remain independent.
int unsigned_conversions_independent_bad(int s, int t) {
  int* p = NULL;
  unsigned u = s;
  unsigned v = t;
  if (s < 0 && t >= 0 && t <= 100 && u != v)
    return *p;
  return 0;
}

int repeated_unsigned_conversion_ok(int s) {
  int* p = NULL;
  unsigned u = s;
  unsigned v = s;
  if (u != v)
    return *p;
  return 0;
}

// Floating conversion truncates to zero here; the original negative source stays negative.
int fractional_unsigned_source_bad(double value) {
  int* p = NULL;
  if (value > -1.0 && value < 0.0) {
    unsigned u = value;
    if (u == 0)
      return *p;
  }
  return 0;
}
