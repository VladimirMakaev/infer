/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>

int and_one_is_two_ok(unsigned x) {
  int* p = NULL;
  if ((x & 1u) == 2)
    return *p;
  return 0;
}

int and_mask_above_mask_ok(unsigned x) {
  int* p = NULL;
  if ((x & 0xF0u) > 0xF0u)
    return *p;
  return 0;
}

int mod_two_is_two_ok(unsigned x) {
  int* p = NULL;
  if (x % 2u == 2)
    return *p;
  return 0;
}

int and_one_is_one_bad(unsigned x) {
  int* p = NULL;
  if ((x & 1u) == 1)
    return *p;
  return 0;
}

int reversed_mask_above_mask_ok(unsigned x) {
  int* p = NULL;
  if ((0xF0u & x) > 0xF0u)
    return *p;
  return 0;
}

int signed_mask_below_zero_ok(int x) {
  int* p = NULL;
  if ((x & 0xF0) < 0)
    return *p;
  return 0;
}

int negative_input_mask_below_zero_ok(int x) {
  int* p = NULL;
  if (x < 0 && (x & 0xF0) < 0)
    return *p;
  return 0;
}

int mask_upper_endpoint_bad(unsigned x) {
  int* p = NULL;
  if ((x & 0xF0u) == 0xF0u)
    return *p;
  return 0;
}

int mask_lower_endpoint_bad(unsigned x) {
  int* p = NULL;
  if ((x & 0xF0u) == 0)
    return *p;
  return 0;
}

int negative_input_upper_endpoint_bad(int x) {
  int* p = NULL;
  if (x < 0 && (x & 0xF0) == 0xF0)
    return *p;
  return 0;
}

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
