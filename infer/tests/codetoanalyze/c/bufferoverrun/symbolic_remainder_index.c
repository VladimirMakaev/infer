/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>

/* Known false positives. The helper indexes with (N - (i + 1)) % N converted to size_t, into an
   array whose size only its callers know, so the access is checked at the callers. The remainder
   of a symbolic dividend whose sign is undecidable is kept only as the interval [1-N, N-1], with
   no dependency on i; its conversion to size_t is then the whole range, and every caller is
   reported, including those whose i keeps the dividend non-negative. The FP_ rows disappear when
   a caller can resolve the remainder with its own value of i; the _bad controls make the dividend
   negative, so the conversion really wraps, and must stay reported. */

#define SYMREM_N 7

static void symrem_put_mirror(double* a, int i) {
  size_t idx = (SYMREM_N - (i + 1)) % SYMREM_N;
  a[idx] = 1.0;
}

static void symrem_loop_mid(double* a, int mid) {
  for (int i = 0; i < mid; ++i) {
    symrem_put_mirror(a, i);
  }
}

void FP_symrem_loop_below_half_ok(void) {
  double a[SYMREM_N];
  symrem_loop_mid(a, SYMREM_N / 2);
}

void FP_symrem_constant_index_ok(void) {
  double a[SYMREM_N];
  symrem_put_mirror(a, 2); /* (7 - 3) % 7 = 4 */
}

void FP_symrem_loop_whole_range_ok(void) {
  double a[SYMREM_N];
  for (int i = 0; i < SYMREM_N; ++i) {
    symrem_put_mirror(a, i); /* 6 - i in 0..6 */
  }
}

void symrem_loop_past_range_bad(void) {
  double a[SYMREM_N];
  symrem_loop_mid(a, 10); /* i = 7..9 give -1..-3, converted to SIZE_MAX-2..SIZE_MAX */
}

void symrem_negative_constant_dividend_bad(void) {
  double a[SYMREM_N];
  symrem_put_mirror(a, 10); /* (7 - 11) % 7 = -4 */
}
