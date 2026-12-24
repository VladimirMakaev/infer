/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>

// An unsigned left shift is modelled as a multiplication by a power of two,
// without the wrap-around, so the bits shifted out are never lost.

// for a 32-bit unsigned x both sides are always equal, so the branch is dead
int FP_shl_shr_matches_mask_ok(unsigned x) {
  int* p = NULL;
  if (((x << 1) >> 1) != (x & 0x7fffffffu)) {
    return *p;
  }
  return 0;
}

// x == 0x80000000 reaches the dereference
int FN_shl_drops_high_bit_bad(unsigned x) {
  int* p = NULL;
  if (x != 0 && (x << 1) == 0) {
    return *p;
  }
  return 0;
}

int FN_shl_constant_high_bit_bad() {
  unsigned x = 0x80000000u;
  int* p = NULL;
  if ((x << 1) == 0) {
    return *p;
  }
  return 0;
}

// x == 0x80000000 reaches the dereference, and it is reported
int shl_shr_differs_from_x_bad(unsigned x) {
  int* p = NULL;
  if (((x << 1) >> 1) != x) {
    return *p;
  }
  return 0;
}

int shl_small_value_ok(unsigned x) {
  int* p = NULL;
  if (x < 16 && (x << 1) > 32) {
    return *p;
  }
  return 0;
}
