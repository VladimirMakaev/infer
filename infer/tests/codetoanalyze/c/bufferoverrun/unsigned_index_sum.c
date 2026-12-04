/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>
#include <stdint.h>

int index_choose(void);

/* An unsigned index addition has the value of the sum modulo 2^w. The access check reduces a sum
   that lies wholly above the range (see wrapped_unsigned_index.c), but only in a procedure whose
   intervals are exact: no other integer operation in it may wrap, since a stored, compared or
   converted wrapped value differs from the C value. INTEGER_OVERFLOW still reports each wrapping
   addition; _ok and _bad name the access. */

void unsigned_index_sum_32_wraps_ok(void) {
  int a[3] = {0};
  for (int t = -3; t <= -1; ++t) {
    a[(uint32_t)t + 3u] = 1;
  }
}

void unsigned_index_sum_no_wrap_bad(void) {
  int a[4] = {0};
  size_t u = index_choose() ? 5 : 5;
  a[u + 3] = 1;
}

/* t == -4 gives SIZE_MAX */
void unsigned_index_sum_partly_wraps_bad(void) {
  int a[3] = {0};
  const size_t half = 3;
  for (int t = -4; t <= -1; ++t) {
    a[t + half] = 1;
  }
}

/* a real wrap below zero */
void unsigned_index_difference_bad(void) {
  int a[3] = {0};
  size_t z = index_choose() ? 0 : 0;
  a[z - 1] = 1;
}

/* An earlier wrap makes the operands of the index differ from their C values: none is reduced. */

/* u + 2u < 2u holds in C, so n is 2 and the index 1 overruns */
void wrapped_branch_then_index_bad(void) {
  char a[1] = {0};
  uint32_t u = index_choose() ? UINT32_MAX : UINT32_MAX;
  uint32_t n = u + 2u < 2u ? 2u : 1u;
  a[n + UINT32_MAX] = 1;
}

/* (size_t)(u + 2u) is 1 in C */
void wrapped_widened_inline_bad(void) {
  char a[1] = {0};
  uint32_t u = index_choose() ? UINT32_MAX : UINT32_MAX;
  a[(size_t)(u + 2u) + (SIZE_MAX - UINT32_MAX - 1ull)] = 1;
}

void wrapped_widened_stored_bad(void) {
  char a[1] = {0};
  uint32_t u = index_choose() ? UINT32_MAX : UINT32_MAX;
  uint32_t small = u + 2u;
  size_t large = small;
  a[large + (SIZE_MAX - UINT32_MAX - 1ull)] = 1;
}

/* (u + 2u) / 2u is 0 in C */
void wrapped_divided_inline_bad(void) {
  char a[1] = {0};
  uint32_t u = index_choose() ? UINT32_MAX : UINT32_MAX;
  a[(u + 2u) / 2u + UINT32_C(0x80000000)] = 1;
}

void wrapped_divided_stored_bad(void) {
  char a[1] = {0};
  uint32_t u = index_choose() ? UINT32_MAX : UINT32_MAX;
  uint32_t half = (u + 2u) / 2u;
  a[half + UINT32_C(0x80000000)] = 1;
}

/* only an addition at the access is reduced: a stored sum keeps its unbounded value */
void FP_unsigned_index_stored_sum_ok(void) {
  int a[3] = {0};
  const size_t half = 3;
  for (int t = -3; t <= -1; ++t) {
    size_t i = t + half;
    a[i] = 1;
  }
}

/* an addition of an unknown value may wrap anywhere in the procedure, which keeps every sum */
void FP_wrapped_index_beside_unknown_sum_ok(void) {
  int a[3] = {0};
  const size_t half = 3;
  uint32_t v = (uint32_t)index_choose() + 1u;
  for (int t = -3; t <= -1; ++t) {
    a[t + half] = (int)v;
  }
}
