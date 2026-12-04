/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <limits.h>
#include <stddef.h>
#include <stdint.h>

/* _ok and _bad name the array access. Each wrapping operation is also reported by the separate
   unsigned INTEGER_OVERFLOW check, which is unchanged. */

int unsigned_wrap_choose(void);

/* t converts to SIZE_MAX-2..SIZE_MAX, and adding half wraps to 0..2. */
void signed_offset_plus_unsigned_half_ok(void) {
  int a[7];
  const size_t half = 3;
  for (int t = -(int)half; t <= -1; ++t) {
    a[t + half] = 0;
  }
}

void signed_offset_plus_unsigned32_half_ok(void) {
  int a[7];
  const unsigned int half = 3;
  for (int t = -(int)half; t <= -1; ++t) {
    a[t + half] = 0;
  }
}

/* The wrapped indices 0..2 are checked, not dropped: index 2 is out of bounds. */
void signed_offset_plus_unsigned_half_bad(void) {
  int a[2];
  const size_t half = 3;
  for (int t = -(int)half; t <= -1; ++t) {
    a[t + half] = 0;
  }
}

/* No unsigned operation is involved: the index is genuinely negative. */
void negative_signed_index_bad(void) {
  int a[7];
  for (int t = -3; t <= -1; ++t) {
    a[t] = 0;
  }
}

/* count - 1 is UINT64_MAX, a multiple of 5: slot 0. The remainder is still computed on the
   negative value the analysis keeps for an unsigned underflow (-1 % 5 is -1), and the conversion
   to uint32_t then reads that as UINT32_MAX. */
void FP_ring_slot_before_first_ok(void) {
  int ring[5];
  uint64_t count = 0;
  uint32_t slot = (uint32_t)((count - 1) % 5);
  ring[slot] = 1;
}

/* UINT32_MAX is a multiple of 5 as well; the same limitation gives index -1. */
void FP_ring_slot32_before_first_ok(void) {
  int ring[5];
  uint32_t count = 0;
  ring[(count - 1) % 5] = 1;
}

/* UINT64_MAX % 6 is 3: out of bounds either way. */
void ring_slot_before_first_bad(void) {
  int ring[3];
  uint64_t count = 0;
  ring[(count - 1) % 6] = 1;
}

/* Without the modulo the index is UINT64_MAX. */
void previous_of_zero_count_bad(void) {
  int ring[5];
  uint64_t count = 0;
  ring[count - 1] = 1;
}

/* count - 1 is either UINT64_MAX or in 0..2: a result across one wrap boundary keeps its negative
   lower bound and its report. */
void previous_of_maybe_zero_count_bad(void) {
  int ring[5];
  uint64_t count = unsigned_wrap_choose() ? 0 : 3;
  ring[count - 1] = 1;
}

/* x - 1 < UINT64_MAX holds for x in 1..2. Pruning x through x < UINT64_MAX + 1 must not
   reduce that bound to x < 0 and make the access unreachable. */
void subtract_then_compare_to_max_bad(void) {
  int a[1];
  uint64_t x = unsigned_wrap_choose() ? 1 : 2;
  if (x - 1 < UINT64_MAX) {
    a[x] = 0;
  }
}

/* 0x80000001 * 2 is 2 modulo 2^32. */
void unsigned_product_wraps_bad(void) {
  int a[2];
  uint32_t high = 0x80000001u;
  a[high * 2u] = 0;
}

/* zero - 1 wraps to UINT_MAX, and adding 0 or 1 gives UINT_MAX or 0: index can be 0. */
void composed_wrap_reaches_zero_bad(void) {
  int a[1];
  unsigned zero = 0;
  unsigned addend = unsigned_wrap_choose() ? 0u : 1u;
  unsigned index = (zero - 1u) + addend;
  if (index == 0u) {
    a[1] = 1;
  }
}

/* No unsigned value exceeds UINT_MAX. */
void composed_wrap_beyond_max_ok(void) {
  int a[1];
  unsigned zero = 0;
  unsigned addend = unsigned_wrap_choose() ? 0u : 1u;
  unsigned index = (zero - 1u) + addend;
  unsigned max = UINT_MAX;
  if (index > max) {
    a[1] = 1;
  }
}

/* The product crosses two wrap boundaries; it still never exceeds UINT_MAX. */
void product_across_cycles_beyond_max_ok(void) {
  int a[1];
  unsigned zero = 0;
  unsigned factor = unsigned_wrap_choose() ? 1u : 3u;
  unsigned product = (zero - 1u) * factor;
  unsigned max = UINT_MAX;
  if (product > max) {
    a[1] = 1;
  }
}

/* x + 2 wraps to 0 or 1, so the guard always holds and x is UINT_MAX - 1 or UINT_MAX inside. */
void wrapping_guard_true_branch_bad(void) {
  int a[1];
  unsigned max = UINT_MAX;
  unsigned x = unsigned_wrap_choose() ? max - 1 : max;
  if (x + 2u <= 1u) {
    a[x] = 1;
  }
}

void wrapping_guard_false_branch_ok(void) {
  int a[1];
  unsigned max = UINT_MAX;
  unsigned x = unsigned_wrap_choose() ? max - 1 : max;
  if (x + 2u <= 1u) {
  } else {
    a[1] = 1;
  }
}

/* The guard must not make the code after it unreachable. */
void wrapping_guard_join_bad(void) {
  int a[1];
  unsigned max = UINT_MAX;
  unsigned x = unsigned_wrap_choose() ? max - 1 : max;
  if (x + 2u <= 1u) {
    unsigned_wrap_choose();
  }
  a[1] = 1;
}

/* The same guard through a stored sum. */
void wrapping_stored_sum_guard_bad(void) {
  int a[1];
  unsigned max = UINT_MAX;
  unsigned x = unsigned_wrap_choose() ? max - 1 : max;
  unsigned y = x + 2u;
  if (y <= 1u) {
    a[x] = 1;
  }
}

/* x + 1 is UINT_MAX or 0 here, and the guard holds for x == UINT_MAX. A result across the 2^32
   boundary keeps its unbounded value [UINT_MAX, 2^32], which is never 0. */
void FN_spanning_guard_true_branch_bad(void) {
  int a[1];
  unsigned max = UINT_MAX;
  unsigned x = unsigned_wrap_choose() ? max - 1 : max;
  if (x + 1u == 0u) {
    a[x] = 1;
  }
}

/* The other half of the same boundary: y == UINT_MAX is reachable. */
void spanning_sum_reaches_max_bad(void) {
  int a[1];
  unsigned max = UINT_MAX;
  unsigned x = unsigned_wrap_choose() ? max - 1 : max;
  unsigned y = x + 1u;
  if (y == UINT_MAX) {
    a[1] = 1;
  }
}

/* y < 1 only for y == 0. */
void spanning_sum_below_one_ok(void) {
  int a[1];
  unsigned max = UINT_MAX;
  unsigned x = unsigned_wrap_choose() ? max - 1 : max;
  unsigned y = x + 1u;
  if (y < 1u) {
    a[y] = 1;
  }
}

void widened_spanning_sum_reaches_max_bad(void) {
  int a[1];
  uint32_t x = unsigned_wrap_choose() ? UINT32_MAX - 1u : UINT32_MAX;
  uint64_t y = (uint64_t)(x + 1u);
  if (y == UINT32_MAX) {
    a[1] = 1;
  }
}

/* A left shift agrees with the multiplication: both are 2. */
void shifted_equals_doubled_bad(void) {
  int a[1];
  unsigned x = 0x80000001u;
  if (x * 2u == (x << 1)) {
    a[1] = 1;
  }
}

void shifted_differs_from_doubled_join_bad(void) {
  int a[1];
  unsigned x = 0x80000001u;
  if (x * 2u != (x << 1)) {
    return;
  }
  a[1] = 1;
}

/* UINT_MAX / UINT_MAX is 1. */
void wrapped_quotient_guard_bad(void) {
  int a[1];
  unsigned n = 0, m = 0;
  if ((n - 1u) / (m - 1u) == 1u) {
    a[1] = 1;
  }
}

/* (UINT_MAX - 2) % (UINT_MAX - 2) is 0. */
void wrapped_remainder_guard_bad(void) {
  int a[1];
  unsigned n = 0, m = 0;
  if ((n - 3u) % (m - 3u) == 0u) {
    a[1] = 1;
  }
}

void wrapped_dividend_maybe_zero_divisor_bad(void) {
  int a[1];
  unsigned n = 0;
  unsigned divisor = unsigned_wrap_choose() ? 0u : 1u;
  if ((n - 1u) / divisor == UINT_MAX) {
    a[1] = 1;
  }
}

/* For x == UINT_MAX - 1, x + 1 is UINT_MAX and adding 2 wraps again. */
unsigned spanning_sum_plus_two(void) {
  unsigned max = UINT_MAX;
  unsigned x = unsigned_wrap_choose() ? max - 1 : max;
  unsigned y = x + 1u;
  return y + 2u;
}

/* Subtracting 0 never wraps. */
unsigned spanning_sum_minus_zero(void) {
  unsigned max = UINT_MAX;
  unsigned x = unsigned_wrap_choose() ? max - 1 : max;
  unsigned y = x + 1u;
  return y - 0u;
}

/* Two underflows by UINT_MAX sum to 2, never UINT_MAX. */
void negative_cycles_sum_ok(void) {
  int a[1];
  unsigned n = 0, m = 0;
  unsigned y = (n - UINT_MAX) + (m - UINT_MAX);
  if (y == UINT_MAX) {
    a[1] = 1;
  }
}

/* The narrowing conversion of a 64-bit underflow is UINT32_MAX. */
void narrowed_underflow_index_bad(void) {
  int a[1];
  uint64_t count = 0;
  uint32_t index = (uint32_t)(count - 1);
  a[index] = 1;
}
