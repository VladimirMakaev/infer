/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>

// For an unsigned x, `x & (2^k - 1)` and `x % 2^k` are the same number, but the
// two forms are kept as unrelated values, so a condition that needs them to
// differ is not seen to be impossible.
int FP_and_one_differs_from_mod_two_ok(unsigned x) {
  int* p = NULL;
  if ((x & 1u) == 0 && (x % 2u) == 1) {
    return *p;
  }
  return 0;
}

int FP_and_three_differs_from_mod_four_ok(unsigned x) {
  int* p = NULL;
  if ((x & 3u) == 0 && (x % 4u) == 2) {
    return *p;
  }
  return 0;
}

// the same contradiction written with one form only
int mod_two_differs_from_mod_two_ok(unsigned x) {
  int* p = NULL;
  if ((x % 2u) == 0 && (x % 2u) == 1) {
    return *p;
  }
  return 0;
}

// the two forms agree, so the dereference is reachable
int and_one_agrees_with_mod_two_bad(unsigned x) {
  int* p = NULL;
  if ((x & 1u) == 0 && (x % 2u) == 0) {
    return *p;
  }
  return 0;
}
