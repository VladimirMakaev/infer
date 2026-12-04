/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <algorithm>

namespace std_clamp {

// distinct functions, so that their results are unrelated
int unknown_size();
int unknown_count();
int unknown_lo();
int unknown_hi();
int first_input();
int second_input();
int third_input();

// zeroed storage for n elements, null when n is 0
struct Buffer {
  int* data = nullptr;

  explicit Buffer(int n) {
    if (n > 0) {
      data = new int[n]();
    }
  }

  ~Buffer() { delete[] data; }
};

// a positive count implies a positive size, so the storage was allocated
int sum_clamped_count_ok() {
  int n = unknown_size();
  if (n < 0) {
    return 0;
  }
  Buffer buffer(n);
  int count = std::clamp(unknown_count(), 0, n);
  int sum = 0;
  for (int i = 0; i < count; i++) {
    sum += buffer.data[i];
  }
  return sum;
}

// the count can be 1 when the buffer is empty
int sum_count_clamped_above_buffer_bad() {
  int n = unknown_size();
  if (n < 0 || n > 1000) {
    return 0;
  }
  Buffer buffer(n);
  int count = std::clamp(unknown_count(), 0, n + 1);
  int sum = 0;
  for (int i = 0; i < count; i++) {
    sum += buffer.data[i];
  }
  return sum;
}

int clamp_result_within_bounds_ok() {
  int lo = unknown_lo();
  int hi = unknown_hi();
  if (hi < lo) {
    return 0;
  }
  int r = std::clamp(unknown_count(), lo, hi);
  if (r < lo || hi < r) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int clamp_result_reaches_upper_bound_bad() {
  if (std::clamp(unknown_count(), 0, 10) == 10) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// each result can be 5, whatever the number of clamps on the path
int three_clamps_bad() {
  const int x = std::clamp(first_input(), 0, 10);
  const int y = std::clamp(second_input(), 0, 10);
  const int z = std::clamp(third_input(), 0, 10);
  if (x == 5 && y == 5 && z == 5) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int clamp_known_values_ok() {
  if (std::clamp(5, 0, 10) != 5 || std::clamp(-3, 0, 10) != 0 ||
      std::clamp(12, 0, 10) != 10) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// the result refers to the argument it selects
int clamp_returns_reference_to_value_ok() {
  int v = 5;
  int lo = 0;
  int hi = 10;
  if (&std::clamp(v, lo, hi) != &v) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

} // namespace std_clamp
