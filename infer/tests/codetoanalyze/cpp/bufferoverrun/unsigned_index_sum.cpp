/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <cstdint>
#include <vector>

int index_choose();

// An unsigned index addition has the value of the sum modulo 2^w: a negative int converted to
// size_t is near SIZE_MAX, so adding back a small constant wraps into the vector. The index is
// reduced only when no other integer operation of the procedure may wrap. _ok and _bad name the
// access; INTEGER_OVERFLOW still reports each wrapping addition.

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

// u + 2u < 2u holds in C, so n is 2 and the index 1 overruns
void vector_wrapped_branch_then_index_bad() {
  std::vector<char> a(1);
  std::size_t u = index_choose() ? SIZE_MAX : SIZE_MAX;
  std::size_t n = u + 2u < 2u ? 2u : 1u;
  a[n + SIZE_MAX] = 1;
}

// (size_t)(u + 2u) is 1 in C
void vector_wrapped_widened_bad() {
  std::vector<char> a(1);
  std::uint32_t u = index_choose() ? UINT32_MAX : UINT32_MAX;
  a[(std::size_t)(u + 2u) + (SIZE_MAX - UINT32_MAX - std::size_t{1})] = 1;
}
