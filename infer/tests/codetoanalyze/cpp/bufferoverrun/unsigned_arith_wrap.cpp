/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <array>
#include <cstddef>
#include <cstdint>
#include <vector>

// _ok and _bad name the array access; each wrap is also reported by the separate unsigned
// INTEGER_OVERFLOW check, which is unchanged.
namespace unsigned_arith_wrap {

// t + half is computed as size_t: SIZE_MAX-2..SIZE_MAX plus 3 wraps to 0..2.
void fill_leading_edge_ok() {
  const size_t half = 3;
  std::vector<double> result(2 * half + 1);
  for (int t = -int(half); t <= -1; ++t) {
    result[t + half] = t;
  }
}

void fill_leading_edge_bad() {
  const size_t half = 3;
  std::vector<double> result(half - 1);
  for (int t = -int(half); t <= -1; ++t) {
    result[t + half] = t;
  }
}

// count - 1 wraps to UINT64_MAX, a multiple of 5; the remainder is still computed on the
// negative value kept for the underflow (-1 % 5 is -1).
void FP_ring_slot_before_first_ok() {
  std::array<int, 5> ring{};
  uint64_t count = 0;
  ring[(count - 1) % ring.size()] = 1;
}

// An empty buffer has no last element: size() - 1 is SIZE_MAX.
double last_sample_of_empty_bad() {
  std::vector<double> samples;
  return samples[samples.size() - 1];
}

} // namespace unsigned_arith_wrap
