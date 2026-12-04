/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>
#include <stdint.h>

int index_choose(void);

/* An unsigned index addition has the value of the sum modulo 2^w. A negative int converted to
   size_t is near SIZE_MAX, so adding back a small constant wraps into the array. _ok and _bad
   name the access; INTEGER_OVERFLOW still reports each wrapping addition. */

void unsigned_index_sum_wraps_ok(void) {
  int a[3] = {0};
  const size_t half = 3;
  for (int t = -3; t <= -1; ++t) {
    a[t + half] = 1;
  }
}

void unsigned_index_sum_wraps_bad(void) {
  int a[2] = {0};
  const size_t half = 3;
  for (int t = -3; t <= -1; ++t) {
    a[t + half] = 1;
  }
}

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

/* only an addition at the access is reduced: a stored sum keeps its unbounded value */
void FP_unsigned_index_stored_sum_ok(void) {
  int a[3] = {0};
  const size_t half = 3;
  for (int t = -3; t <= -1; ++t) {
    size_t i = t + half;
    a[i] = 1;
  }
}

/* a real wrap below zero */
void unsigned_index_difference_bad(void) {
  int a[3] = {0};
  size_t z = index_choose() ? 0 : 0;
  a[z - 1] = 1;
}
