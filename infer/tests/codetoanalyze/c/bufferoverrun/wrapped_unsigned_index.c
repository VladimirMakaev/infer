/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>

/* Known false positives. A negative int offset added to an unsigned value is converted to the
   unsigned type first, and the sum wraps back into range: for t in -3..-1, t + half is 0..2. The
   analysis converts the offset's bounds to SIZE_MAX-2..SIZE_MAX but then adds without reducing
   modulo the type's range, so the sum lies above the range and the access is reported as an
   overrun. Mixing a converted operand with unreduced arithmetic is the inconsistency: the FP_ rows
   disappear once the sum is computed consistently, for instance with the operand's source value,
   which is congruent to the C result. The _bad controls, an array too small for the wrapped
   indices, a genuinely negative index, and a converted sum that really is out of range, must stay
   reported. Each wrapping operation is also reported by the separate unsigned overflow check, by
   design. */

void FP_wrapped_index_signed_offset_plus_half_ok(void) {
  int a[7];
  const size_t half = 3;
  for (int t = -(int)half; t <= -1; ++t) {
    a[t + half] = 0;
  }
}

void wrapped_index_too_small_array_bad(void) {
  int a[2];
  const size_t half = 3;
  for (int t = -(int)half; t <= -1; ++t) {
    a[t + half] = 0;
  }
}

void wrapped_index_negative_signed_index_bad(void) {
  int a[7];
  for (int t = -3; t <= -1; ++t) {
    a[t] = 0;
  }
}

int FP_wrapped_index_negative_constant_plus_unsigned_ok(void) {
  int a[5];
  size_t u = 5;
  int i = -1;
  a[u + i] = 0;
  return a[4];
}

void wrapped_index_converted_sum_out_of_range_bad(void) {
  int a[7];
  int i = -2;
  a[(size_t)i + 1] = 0;
}
