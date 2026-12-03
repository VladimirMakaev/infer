/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>

int and_one_vs_mod_two_ok(unsigned x) {
  int* p = NULL;
  if ((x & 1u) == 0 && x % 2u == 1)
    return *p;
  return 0;
}

int mod_two_vs_mod_two_ok(unsigned x) {
  int* p = NULL;
  if (x % 2u == 0 && x % 2u == 1)
    return *p;
  return 0;
}

int and_one_and_mod_two_agree_bad(unsigned x) {
  int* p = NULL;
  if ((x & 1u) == 0 && x % 2u == 0)
    return *p;
  return 0;
}

int guarded_signed_and_mod_ok(int x) {
  int* p = NULL;
  if (x >= 0 && (x & 1) == 0 && x % 2 == 1)
    return *p;
  return 0;
}

int guarded_commuted_mask_ok(int x) {
  int* p = NULL;
  if (x >= 0 && x % 2 == 1 && (1 & x) == 0)
    return *p;
  return 0;
}

int guarded_wider_mask_ok(int x) {
  int* p = NULL;
  if (x >= 0 && (x & 15) == 0 && x % 16 == 1)
    return *p;
  return 0;
}

int guarded_signed_and_mod_agree_bad(int x) {
  int* p = NULL;
  if (x >= 0 && (x & 1) == 1 && x % 2 == 1)
    return *p;
  return 0;
}

int negative_dividend_truncated_remainder_bad(int x) {
  int* p = NULL;
  if (x < 0 && (x & 3) == 3 && x % 4 == -1)
    return *p;
  return 0;
}

int unknown_sign_truncated_remainder_bad(int x) {
  int* p = NULL;
  if ((x & 3) == 3 && x % 4 == -1)
    return *p;
  return 0;
}

int non_power_of_two_mask_bad(int x) {
  int* p = NULL;
  if (x >= 0 && (x & 6) == 6 && x % 7 == 0)
    return *p;
  return 0;
}

int negative_mask_not_normalised_bad(int x) {
  int* p = NULL;
  if (x >= 0 && (x & -4) == 4 && x % 4 == 1)
    return *p;
  return 0;
}

int positive_shifted_negative_base_bad(int x) {
  int* p = NULL;
  if (x == -1 && ((x + 4) & 3) == 3)
    return *p;
  return 0;
}
