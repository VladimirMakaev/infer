/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <limits.h>
#include <stddef.h>
#include <stdint.h>

_Static_assert(SIZE_MAX > UINT_MAX, "requires a size_t wider than unsigned int");

// The other operand (the peer) of an unsigned subtraction whose second operand is a converted
// negative int. A sum computed with the source value -1 of (size_t)k is the C result only if the
// peer's value is its C value modulo 2^w. After an earlier unsigned wrap the analysis can hold a
// peer that is neither, and nothing at the subtraction shows it.

// (zero - 1u) / 2u is 2^31 - 1 in C, but the analysis computes it as 0 (it keeps zero - 1u as -1):
// the index is 2^31. The access is reported, with an offset computed from the wrong peer; adding
// the source value of (size_t)k to that peer would give the in-bounds index 1 and miss it.
void in_range_peer_after_unsigned_underflow_bad(void) {
  unsigned zero = 0;
  unsigned u = zero - 1u;
  size_t peer = u / 2u;
  int k = -1;
  char a[2];
  a[peer - (size_t)k] = 1;
}

// the same peer in a condition: peer - (size_t)k is 2^31, so the branch is always taken; the
// analysis does not take it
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

// the in-range control of the two above: peer - (size_t)k is 1
void FP_zero_peer_ok(void) {
  size_t peer = 0;
  int k = -1;
  char a[2];
  a[peer - (size_t)k] = 1;
}

// (size_t)(zero - 1u) is UINT_MAX, so the index is 2^32; this access and the three below are
// missed
void FN_widened_unsigned_underflow_bad(void) {
  unsigned zero = 0;
  int k = -1;
  char a[1];
  a[(size_t)(zero - 1u) - (size_t)k] = 1;
}

void FN_stored_widened_unsigned_underflow_bad(void) {
  unsigned zero = 0;
  unsigned u = zero - 1u;
  size_t peer = u;
  int k = -1;
  char a[1];
  a[peer - (size_t)k] = 1;
}

void FN_widened_unsigned_underflow_pointer_bad(void) {
  unsigned zero = 0;
  int k = -1;
  char a[1];
  *(a + ((size_t)(zero - 1u) - (size_t)k)) = 1;
}

void FN_widened_unsigned_underflow_guard_bad(void) {
  unsigned zero = 0;
  int k = -1;
  if ((size_t)(zero - 1u) - (size_t)k != 0) {
    char a[1];
    a[1] = 1;
  }
}

// a sum with a symbolic bound: the indices are 0..n
void FN_widened_loop_bad(int n) {
  if (n < 0 || n > 8) {
    return;
  }
  int k = -2;
  char a[2];
  for (unsigned u = 2; u <= (unsigned)n + 2; ++u) {
    a[u + (unsigned)k] = 1;
  }
}

// the indices are 0..7
void widened_loop_ok(void) {
  int k = -2;
  char a[8];
  for (unsigned u = 2; u < 10; ++u) {
    *(a + (u + (unsigned)k)) = 1;
  }
}

// a constant negative lower bound with a symbolic upper bound: the indices are 1..3
void negative_lower_symbolic_upper_bad(unsigned x) {
  int k = -1;
  if (x <= 1) {
    k = x;
  }
  unsigned u = 2;
  char a[2];
  a[u + (unsigned)k] = 1;
}

// a symbolic lower bound below zero: u + (unsigned)k is 0 only for x == 3, then the index is 0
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
