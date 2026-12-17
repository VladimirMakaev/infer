/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdlib.h>

int* return_depends_on_lshift(int x, int* p) {
  if (x < (1 << 7))
    return NULL;
  else
    return p;
}

int return_nonnull_deref1_ok() {
  int y = 0;
  return *return_depends_on_lshift(1000, &y);
}

int return_null_deref1_bad() {
  int y = 0;
  return *return_depends_on_lshift(0, &y);
}

int* return_depends_on_rshift(int x, int* p) {
  if (x < (4 >> 2))
    return NULL;
  else
    return p;
}

int return_nonnull_deref2_ok() {
  int y = 0;
  return *return_depends_on_rshift(2, &y);
}

int return_null_deref2_bad() {
  int y = 0;
  return *return_depends_on_rshift(0, &y);
}

// shifting a 128-bit value by 64 or more is defined
typedef unsigned __int128 uint128;

void wide_shift_left_by_65_ok() {
  uint128 value = 1;
  int amount = 65;
  // 2^65, not 1 << (65 mod 64)
  if ((value << amount) == 2) {
    int* p = NULL;
    *p = 0;
  }
}

void wide_shift_left_by_65_bad() {
  uint128 value = 1;
  int amount = 65;
  if ((value << amount) != 0) {
    int* p = NULL;
    *p = 0;
  }
}

void wide_shift_right_by_64_ok() {
  uint128 value = 1;
  int amount = 64;
  // 0, not 1 >> (64 mod 64)
  if ((value >> amount) != 0) {
    int* p = NULL;
    *p = 0;
  }
}

void wide_shift_right_by_65_bad() {
  uint128 value = 1;
  int amount = 65;
  if ((value >> amount) == 0) {
    int* p = NULL;
    *p = 0;
  }
}

// 2^128 wraps to 0
void wide_shift_left_wraps_to_zero_ok() {
  uint128 value = 2;
  int amount = 127;
  if ((value << amount) != 0) {
    int* p = NULL;
    *p = 0;
  }
}

void wide_shift_left_wraps_to_zero_bad() {
  uint128 value = 2;
  int amount = 127;
  if ((value << amount) == 0) {
    int* p = NULL;
    *p = 0;
  }
}
