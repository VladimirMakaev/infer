/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdlib.h>

// unsigned arithmetic on constants wraps around modulo 2^N

void max_plus_one_is_zero_bad() {
  unsigned x = ~0u;
  if (x + 1u == 0u) {
    int* p = NULL;
    *p = 42;
  }
}

void max_plus_one_is_zero_ok() {
  unsigned x = ~0u;
  if (x + 1u != 0u) {
    int* p = NULL;
    *p = 42;
  }
}

void long_long_max_plus_one_is_zero_bad() {
  unsigned long long x = -1ull;
  if (x + 1ull == 0ull) {
    int* p = NULL;
    *p = 42;
  }
}

void long_long_max_plus_one_is_zero_ok() {
  unsigned long long x = -1ull;
  if (x + 1ull != 0ull) {
    int* p = NULL;
    *p = 42;
  }
}

void zero_minus_one_is_max_bad() {
  unsigned x = 0u;
  if (x - 1u == 4294967295u) {
    int* p = NULL;
    *p = 42;
  }
}

void zero_minus_one_is_max_ok() {
  unsigned x = 0u;
  if (x - 1u != 4294967295u) {
    int* p = NULL;
    *p = 42;
  }
}

// The translation keeps 2 for (_Bool)2 and 16777217 for (float)16777217, so these negations must
// not be folded to 4294967294 and 4278190079: they are 4294967295 and 4278190080.

void negated_bool_conversion_bad() {
  if (-(unsigned)(_Bool)2 != 4294967294u) {
    int* p = NULL;
    *p = 42;
  }
}

void negated_bool_conversion_ok() {
  if (-(unsigned)(_Bool)2 == 4294967294u) {
    int* p = NULL;
    *p = 42;
  }
}

void negated_float_conversion_bad() {
  if (-(unsigned)(float)16777217 != 4278190079u) {
    int* p = NULL;
    *p = 42;
  }
}

void negated_float_conversion_ok() {
  if (-(unsigned)(float)16777217 == 4278190079u) {
    int* p = NULL;
    *p = 42;
  }
}
