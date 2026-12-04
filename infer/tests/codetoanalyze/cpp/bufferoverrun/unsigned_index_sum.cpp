/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <vector>

// An unsigned index addition has the value of the sum modulo 2^w: a negative int converted to
// size_t is near SIZE_MAX, so adding back a small constant wraps into the vector. _ok and _bad
// name the access; INTEGER_OVERFLOW still reports each wrapping addition.

void vector_unsigned_index_sum_wraps_ok() {
  std::vector<double> v(3);
  const size_t half = 3;
  for (int t = -3; t <= -1; ++t) {
    v[t + half] = 1.0;
  }
}

void vector_unsigned_index_sum_wraps_bad() {
  std::vector<double> v(2);
  const size_t half = 3;
  for (int t = -3; t <= -1; ++t) {
    v[t + half] = 1.0;
  }
}

// t == -4 gives SIZE_MAX
void vector_unsigned_index_sum_partly_wraps_bad() {
  std::vector<double> v(3);
  const size_t half = 3;
  for (int t = -4; t <= -1; ++t) {
    v[t + half] = 1.0;
  }
}

void vector_unsigned_index_sum_no_wrap_bad() {
  std::vector<double> v(4);
  size_t u = 5;
  v[u + 3] = 1.0;
}
