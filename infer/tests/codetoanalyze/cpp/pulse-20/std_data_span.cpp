/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <array>
#include <iterator>
#include <span>

namespace std_data_span {

// a span over a std::array views the same elements as std::data

void span_write_seen_by_std_data_bad() {
  std::array<int, 2> a{7, 8};
  std::span<int> s(a);
  s[0] = 0;
  if (std::data(a)[0] == 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void span_reads_initializer_ok() {
  std::array<int, 2> a{7, 8};
  std::span<int> s(a);
  if (s[1] != 8) {
    int* p = nullptr;
    *p = 1;
  }
}

} // namespace std_data_span
