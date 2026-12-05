/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <limits.h>
#include <stddef.h>

// The other operand of an unsigned addition or subtraction with a converted negative operand:
// the sum computed with the source value is used only when that operand is in the range of the
// type and the sum has constant bounds in it.

// (size_t)(zero - 1u) is UINT_MAX, a value the analysis keeps as -1: out of the range of size_t
void widened_unsigned_underflow_bad(void) {
  unsigned zero = 0;
  int k = -1;
  char a[1];
  a[(size_t)(zero - 1u) - (size_t)k] = 1;
}

void stored_widened_unsigned_underflow_bad(void) {
  unsigned zero = 0;
  unsigned u = zero - 1u;
  size_t peer = u;
  int k = -1;
  char a[1];
  a[peer - (size_t)k] = 1;
}

void widened_unsigned_underflow_pointer_bad(void) {
  unsigned zero = 0;
  int k = -1;
  char a[1];
  *(a + ((size_t)(zero - 1u) - (size_t)k)) = 1;
}

void widened_unsigned_underflow_guard_bad(void) {
  unsigned zero = 0;
  int k = -1;
  if ((size_t)(zero - 1u) - (size_t)k != 0) {
    char a[1];
    a[1] = 1;
  }
}

void zero_peer_ok(void) {
  size_t peer = 0;
  int k = -1;
  char a[2];
  a[peer - (size_t)k] = 1;
}

// The analysis computes (zero - 1u) / 2u as 0, a value in range that is not the C value 2^31 - 1,
// and nothing at the subtraction shows it: the index 1 is in bounds for the analysis.
void FN_in_range_peer_after_unsigned_underflow_bad(void) {
  unsigned zero = 0;
  unsigned u = zero - 1u;
  size_t peer = u / 2u;
  int k = -1;
  char a[2];
  a[peer - (size_t)k] = 1;
}

void FN_in_range_peer_after_unsigned_underflow_guard_bad(void) {
  unsigned zero = 0;
  unsigned u = zero - 1u;
  size_t peer = u / 2u;
  int k = -1;
  if (peer - (size_t)k != 1) {
    char a[1];
    a[1] = 1;
  }
}

// a sum with a symbolic bound keeps the converted value: here the default report for index 2
void widened_loop_bad(int n) {
  if (n < 0 || n > 8) {
    return;
  }
  int k = -2;
  char a[2];
  for (unsigned u = 2; u <= (unsigned)n + 2; ++u) {
    a[u + (unsigned)k] = 1;
  }
}

void widened_loop_ok(void) {
  int k = -2;
  char a[8];
  for (unsigned u = 2; u < 10; ++u) {
    *(a + (u + (unsigned)k)) = 1;
  }
}

// a constant negative lower bound with a symbolic upper bound
void negative_lower_symbolic_upper_bad(unsigned x) {
  int k = -1;
  if (x <= 1) {
    k = x;
  }
  unsigned u = 2;
  char a[2];
  a[u + (unsigned)k] = 1;
}

// a symbolic lower bound below zero: the converted value is used
void symbolic_lower_bound_ok(unsigned x) {
  if (x > 3) {
    return;
  }
  int k = -1 - (int)x;
  unsigned u = 4;
  if (u + (unsigned)k == 0) {
    char a[1];
    a[k + 4] = 1;
  }
}
