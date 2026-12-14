/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// [x & (2^k - 1)] and [x % 2^k] are the same number when [x >= 0], but not
// when [x < 0]: [-1 & 1] is 1 while [-1 % 2] is -1

unsigned int bitand_mod_unknown_unsigned(void);

int bitand_mod_unknown_int(void);

// An unsigned type alone does not tell the analysis that [x >= 0]: an unsigned value that wrapped
// around is a negative constant to it, where [x & 1u] and [x % 2u] differ. So for an unknown
// unsigned [x] the two stay unrelated and these contradictions are reported.
int FP_unsigned_low_bit_and_remainder_disagree_ok(void) {
  unsigned int x = bitand_mod_unknown_unsigned();
  if ((x & 1u) == 0 && (x % 2u) == 1) {
    // unreachable
    int* p = 0;
    return *p;
  }
  return 0;
}

int unsigned_low_bit_and_remainder_agree_bad(void) {
  unsigned int x = bitand_mod_unknown_unsigned();
  if ((x & 1u) == 0 && (x % 2u) == 0) {
    // reachable
    int* p = 0;
    return *p;
  }
  return 0;
}

int FP_unsigned_remainder_then_mask_on_the_left_disagree_ok(void) {
  unsigned int x = bitand_mod_unknown_unsigned();
  if ((x % 8u) == 5 && (7u & x) != 5) {
    // unreachable
    int* p = 0;
    return *p;
  }
  return 0;
}

int non_negative_int_remainder_then_mask_on_the_left_disagree_ok(void) {
  int x = bitand_mod_unknown_int();
  if (x >= 0 && (x % 8) == 5 && (7 & x) != 5) {
    // unreachable
    int* p = 0;
    return *p;
  }
  return 0;
}

int non_negative_int_mask_and_remainder_disagree_ok(void) {
  int x = bitand_mod_unknown_int();
  if (x >= 0 && (x & 3) == 0 && (x % 4) == 2) {
    // unreachable
    int* p = 0;
    return *p;
  }
  return 0;
}

// an int may be negative: x == -1 gets here
int int_low_bit_and_negative_remainder_bad(void) {
  int x = bitand_mod_unknown_int();
  if ((x & 1) == 1 && (x % 2) == -1) {
    // reachable
    int* p = 0;
    return *p;
  }
  return 0;
}

// x == -1 gets here
int negative_int_mask_and_remainder_bad(void) {
  int x = bitand_mod_unknown_int();
  if (x < 0 && (x & 3) == 3 && (x % 4) == -1) {
    // reachable
    int* p = 0;
    return *p;
  }
  return 0;
}

// 6 is not of the form 2^k - 1: x == 43 gets here
int unsigned_not_a_mask_bad(void) {
  unsigned int x = bitand_mod_unknown_unsigned();
  if ((x & 6u) == 2 && (x % 7u) == 1) {
    // reachable
    int* p = 0;
    return *p;
  }
  return 0;
}

// [b] wraps around to UINT_MAX when [a == 0], so its low bit is 1
int unsigned_wraparound_then_mask_bad(void) {
  unsigned int a = bitand_mod_unknown_unsigned();
  unsigned int b = a - 1;
  unsigned int low = b & 1u;
  if (a == 0 && low == 1u) {
    // reachable
    int* p = 0;
    return *p;
  }
  return 0;
}

// [s] is -1 when [u] is UINT_MAX: the signed remainder is -1
int unsigned_cast_to_negative_int_remainder_bad(void) {
  unsigned int u = bitand_mod_unknown_unsigned();
  int s = (int)u;
  int r = s % 2;
  if (s == -1 && r == -1) {
    // reachable
    int* p = 0;
    return *p;
  }
  return 0;
}

// [s] is -1 when [u] is UINT_MAX: the low bit of [u] is 1
int unsigned_cast_to_negative_int_mask_bad(void) {
  unsigned int u = bitand_mod_unknown_unsigned();
  int s = (int)u;
  unsigned int low = u & 1u;
  if (s == -1 && low == 1u) {
    // reachable
    int* p = 0;
    return *p;
  }
  return 0;
}
