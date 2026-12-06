/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <limits.h>
#include <stddef.h>

// A signed operand converted to the unsigned type of an addition or subtraction: in C the result
// is computed modulo 2^w, so a negative operand can still give a value in range. The analysis
// does not apply this conversion to the operand's bounds, so most sums are computed with the
// source value: right when the sum lands in range, but an upper wrap is missed (FN_) and a
// narrowing is not seen (FP_). Some sums with -1 are computed above the range instead (FP_). A
// peer that already lost its C value gives a wrong sum (see unsigned_arith_wrong_peer.c). The
// separate unsigned overflow check reports only the two FP_ sums with -1 and the subtraction in
// FN_max_value_after_subtracting_negative_bad; the other wraps here are not reported as overflows.

// u + i is 4 (the same width: unsigned int, whereas wrapped_unsigned_index.c adds to a size_t)
void FP_negative_int_plus_same_width_unsigned_ok(void) {
  int a[5];
  unsigned u = 5;
  int i = -1;
  a[u + i] = 0;
}

// n - k is 12
void unsigned_minus_negative_int_ok(void) {
  int a[20];
  size_t n = 10;
  int k = -2;
  a[n - k] = 0;
}

// the indices are 18..20
void negative_loop_variable_plus_too_large_offset_bad(void) {
  int a[18];
  const size_t half = 3;
  for (int t = -(int)half; t <= -1; ++t) {
    a[t + 2 * half + 15] = 0;
  }
}

// a narrowing conversion of an operand: (unsigned)(2^32 + 2) is 2, so the index is 3; the
// narrowing is not applied and the index is taken as 2^32 + 3
void FP_narrowed_operand_plus_unsigned_ok(void) {
  int a[5];
  long long l = 4294967298LL;
  unsigned u = 1;
  a[(unsigned)l + u] = 0;
}

// (size_t)-3 + 3 is 0, so the branch is taken: the source values give the same sum
void negative_sum_compared_with_zero_bad(void) {
  int t = -3;
  size_t half = 3;
  if (t + half == 0) {
    int a[1];
    a[1] = 0;
  }
}

// a converted operand observed directly: the index is SIZE_MAX - 1 (reported as -2)
void converted_negative_index_bad(void) {
  int a[5];
  int i = -2;
  a[(size_t)i] = 0;
}

// The conversion of a negative constant is done before the analysis, so the addition has no
// converted operand left and its result, 2^32 + 4, is not reduced.
void FP_unsigned_plus_negative_constant_ok(void) {
  int a[5];
  unsigned u = 5;
  a[u + -1] = 0;
}

// The value of x is symbolic, so neither its conversion nor the sum is computed: the comparison
// sees x + 1 <= -1, whereas (size_t)x + 1 is at least SIZE_MAX - 2^31 + 2 (SIZE_MAX for x = -2).
void FN_symbolic_negative_sum_compared_bad(int x) {
  if (x < -1) {
    if (x + (size_t)1 > 100) {
      int a[1];
      a[1] = 0;
    }
  }
}

// (UINT_MAX - 1) - (unsigned)-1 is UINT_MAX, but the analysis does not take the branch
void FN_max_value_after_subtracting_negative_bad(void) {
  unsigned u = UINT_MAX - 1;
  int k = -1;
  if (u - (unsigned)k == UINT_MAX) {
    int a[1];
    a[1] = 0;
  }
}

// Upper wraps: the converted value is needed, the source value -1 gives a sum out of range.

// UINT_MAX - (unsigned)-1 is 0
void FN_upper_wrap_branch_bad(void) {
  unsigned u = UINT_MAX;
  int k = -1;
  if (u - (unsigned)k == 0) {
    int a[1];
    a[1] = 0;
  }
}

void upper_wrap_pointer_ok(void) {
  unsigned u = UINT_MAX;
  int k = -1;
  int a[1];
  int* p = a + (u - (unsigned)k);
  *p = 0;
}

void upper_wrap_widened_offset_ok(void) {
  unsigned u = UINT_MAX;
  int k = -1;
  int a[1];
  size_t offset = u - (unsigned)k;
  int* p = a + offset;
  *p = 0;
}

// the wrapped value stored in a wider variable
void upper_wrap_widened_result_bad(void) {
  unsigned u = UINT_MAX;
  int k = -1;
  size_t s = u - (unsigned)k;
  if (s == 0) {
    int a[1];
    a[1] = 0;
  }
}

void FN_upper_wrap_from_signed_char_bad(void) {
  unsigned long long u = ULLONG_MAX;
  signed char k = -1;
  if (u - (unsigned long long)k == 0) {
    int a[1];
    a[1] = 0;
  }
}

int choose(void);

// k is -1 or 1: UINT_MAX - (unsigned)k is 0 or UINT_MAX - 1
void FN_mixed_sign_upper_wrap_bad(void) {
  unsigned u = UINT_MAX;
  int k = choose() ? -1 : 1;
  if (u - (unsigned)k == 0) {
    int a[1];
    a[1] = 0;
  }
}

// u + (size_t)-2 is SIZE_MAX - 1 or SIZE_MAX
void FN_symbolic_peer_bad(size_t u) {
  int k = -2;
  if (u < 2) {
    if (u + (size_t)k > 100) {
      int a[1];
      a[1] = 0;
    }
  }
}

// u + (unsigned)-12 == UINT_MAX - 11 only for u == 0
void refine_safe_index_ok(int c) {
  unsigned u;
  if (c) {
    u = 0;
  } else {
    u = 10;
  }
  int k = -12;
  if (u + (unsigned)k == UINT_MAX - 11) {
    int a[1];
    a[u] = 0;
  }
}

// u + (unsigned)-12 < UINT_MAX - 7 only for u < 4; the analysis finds the condition always true
// and sees a[u] up to 11
void FP_refine_safe_loop_ok(void) {
  int k = -12;
  int a[5];
  for (unsigned u = 0; u + (unsigned)k < UINT_MAX - 7; ++u) {
    if (u >= 12) {
      return;
    }
    a[u] = 0;
  }
}
