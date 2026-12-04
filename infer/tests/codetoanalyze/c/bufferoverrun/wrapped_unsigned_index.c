/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>

/* Known false positive. A negative int offset added to an unsigned half-width is converted to the
   unsigned type first, and the sum wraps back into range: for t in -3..-1, t + half is 0..2. The
   analysis keeps the converted offset as SIZE_MAX-2..SIZE_MAX and does not reduce the sum modulo
   the type's range, so the access is reported as an overrun. The FP_ row disappears when an
   unsigned result that lies wholly above the type range is reduced; the _bad controls, an array
   too small for the wrapped indices and a genuinely negative index, must stay reported. Each
   wrapping operation is also reported by the separate unsigned overflow check, by design. */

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
