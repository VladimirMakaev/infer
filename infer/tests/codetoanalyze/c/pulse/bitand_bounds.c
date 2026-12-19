/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>

// a comparison of x & m, for a constant m in [0, 256], with a constant in
// [0, 256] that no value in [0, m] satisfies is false, on either side of the
// operator

int and_one_is_two_ok(unsigned x) {
  int* p = NULL;
  if ((x & 1u) == 2)
    return *p;
  return 0;
}

int and_mask_above_mask_ok(unsigned x) {
  int* p = NULL;
  if ((x & 0x70u) > 0x70u)
    return *p;
  return 0;
}

int reversed_mask_above_mask_ok(unsigned x) {
  int* p = NULL;
  if ((0x70u & x) > 0x70u)
    return *p;
  return 0;
}

int wide_mask_above_mask_ok(unsigned x) {
  int* p = NULL;
  if ((x & 0xF0u) > 0xF0u)
    return *p;
  return 0;
}

int signed_mask_below_zero_ok(int x) {
  int* p = NULL;
  if ((x & 0x70) < 0)
    return *p;
  return 0;
}

int negative_input_mask_below_zero_ok(int x) {
  int* p = NULL;
  if (x < 0 && (x & 0x70) < 0)
    return *p;
  return 0;
}

int narrowing_cast_of_small_mask_below_zero_ok(unsigned x) {
  int* p = NULL;
  if ((signed char)(x & 127u) < 0)
    return *p;
  return 0;
}

int else_of_mask_not_two_ok(unsigned x) {
  int* p = NULL;
  if ((x & 1u) != 2)
    return 0;
  return *p;
}

int mod_two_is_two_ok(unsigned x) {
  int* p = NULL;
  if (x % 2u == 2)
    return *p;
  return 0;
}

// the decision keeps every value the mask can produce

int and_one_is_one_bad(unsigned x) {
  int* p = NULL;
  if ((x & 1u) == 1)
    return *p;
  return 0;
}

int mask_upper_endpoint_bad(unsigned x) {
  int* p = NULL;
  if ((x & 0x70u) == 0x70u)
    return *p;
  return 0;
}

int mask_lower_endpoint_bad(unsigned x) {
  int* p = NULL;
  if ((x & 0x70u) == 0)
    return *p;
  return 0;
}

int reversed_mask_upper_endpoint_bad(unsigned x) {
  int* p = NULL;
  if ((0x70u & x) == 0x70u)
    return *p;
  return 0;
}

int wide_mask_upper_endpoint_bad(unsigned x) {
  int* p = NULL;
  if ((x & 0xF0u) >= 0xF0u)
    return *p;
  return 0;
}

int negative_input_upper_endpoint_bad(int x) {
  int* p = NULL;
  if (x < 0 && (x & 0x70) == 0x70)
    return *p;
  return 0;
}

// x = 0x10 gives b == 1: a conversion to _Bool keeps the value in [0, m]
int bool_conversion_of_mask_is_one_bad(unsigned x) {
  int* p = NULL;
  _Bool b = x & 0x70u;
  if (b == 1)
    return *p;
  return 0;
}

// negative and unknown masks give no bound

int negative_mask_result_bad(int x) {
  int* p = NULL;
  if ((x & -4) < 0)
    return *p;
  return 0;
}

int unknown_mask_result_bad(int x, int mask) {
  int* p = NULL;
  if ((x & mask) < 0)
    return *p;
  return 0;
}

// a narrowing conversion that can change a value in [0, m] gives no bound:
// x = 200 gives (signed char)200 == -56
int narrowing_cast_of_mask_below_zero_bad(unsigned x) {
  int* p = NULL;
  if ((signed char)(x & 255u) < 0)
    return *p;
  return 0;
}

// x = 200 gives c == -56
int implicit_narrowing_of_mask_below_zero_bad(unsigned x) {
  int* p = NULL;
  signed char c = x & 255u;
  if (c < 0)
    return *p;
  return 0;
}

// a mask above 256 gives no bound: a conversion to a floating type, which the
// frontend leaves out, could round it; x = 0x1FFFFFE gives 33554432.0f on both
// sides
int float_rounding_of_wide_mask_bad(unsigned x) {
  int* p = NULL;
  if ((float)(x & 0x1FFFFFEu) >= 0x1FFFFFFu)
    return *p;
  return 0;
}

// the bound is not recorded: arithmetic, bit-fields and conversions of the
// masked value are evaluated as for any other value

// x = 0 gives y == 128 and (signed char)y == -128
int narrowed_sum_below_zero_bad(unsigned x) {
  int y = (x & 1u) + 128u;
  int* p = NULL;
  if ((signed char)y < 0)
    return *p;
  return 0;
}

int implicit_narrowed_sum_below_zero_bad(int x) {
  signed char y = (1 & x) + 128;
  int* p = NULL;
  if (y < 0)
    return *p;
  return 0;
}

int narrowed_sum_in_condition_below_zero_bad(unsigned x) {
  int* p = NULL;
  if ((signed char)((x & 1u) + 128u) < 0)
    return *p;
  return 0;
}

// x = 0 gives y == UINT_MAX - 1
int wrapped_difference_above_one_bad(unsigned x) {
  unsigned y = (x & 1u) - 2u;
  int* p = NULL;
  if (y > 1u)
    return *p;
  return 0;
}

int wrapped_difference_in_condition_above_one_bad(unsigned x) {
  int* p = NULL;
  if ((x & 1u) - 2u > 1u)
    return *p;
  return 0;
}

// x = 1 stores -1 in a signed one-bit field
int signed_bitfield_of_mask_below_zero_bad(int x) {
  struct {
    signed int value : 1;
  } s;
  s.value = x & 1;
  int* p = NULL;
  if (s.value < 0)
    return *p;
  return 0;
}

// (x & 1u) + 2u is never 0, so b == 1
int bool_of_mask_sum_is_one_bad(unsigned x) {
  _Bool b = (x & 1u) + 2u;
  int* p = NULL;
  if (b == 1)
    return *p;
  return 0;
}

// both casts of y < 129, i.e. y == 128, give -128
int narrowed_sum_casts_agree_ok(int x) {
  int y = (x & 1) + 128;
  signed char before = (signed char)y;
  if (y < 129) {
    signed char after = (signed char)y;
    int* p = NULL;
    if (before != after)
      return *p;
  }
  return 0;
}

// expected FP: only a comparison that reads x & m itself is decided; a masked
// value read from a variable is unconstrained
int FP_stored_mask_result_above_mask_ok(unsigned x) {
  unsigned v = x & 1u;
  int* p = NULL;
  if (v == 2)
    return *p;
  return 0;
}

// expected FP: a mask read from a variable is not a constant of the condition
int FP_mask_in_variable_above_mask_ok(unsigned x) {
  unsigned mask = 1u;
  int* p = NULL;
  if ((x & mask) == 2)
    return *p;
  return 0;
}

// expected FP: masks above 256 are not used
int FP_mask_above_256_above_mask_ok(unsigned x) {
  int* p = NULL;
  if ((x & 0x1F0u) > 0x1F0u)
    return *p;
  return 0;
}

// expected FN: the frontend leaves out the conversion of 2 to _Bool, so the
// condition reads (x & 1u) == 2; x = 1 reaches the dereference
int FN_mask_compared_to_bool_literal_bad(unsigned x) {
  int* p = NULL;
  if ((x & 1u) == (_Bool)2)
    return *p;
  return 0;
}
