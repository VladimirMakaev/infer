/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <vector>

// A negative loop variable converted to size_t, plus a size: the indices of the vector accesses are
// 0..2. The analysis converts the bounds of t to SIZE_MAX-2..SIZE_MAX and adds without reducing
// the result, so it sees 2^64..2^64+2.

void FP_vector_negative_loop_variable_plus_size_ok() {
  std::vector<double> v(18);
  const size_t half = 3;
  for (int t = -int(half); t <= -1; ++t) {
    v[t + half] = 0;
  }
}

void vector_negative_loop_variable_plus_size_too_small_bad() {
  std::vector<double> v(2);
  const size_t half = 3;
  for (int t = -int(half); t <= -1; ++t) {
    v[t + half] = 0;
  }
}
