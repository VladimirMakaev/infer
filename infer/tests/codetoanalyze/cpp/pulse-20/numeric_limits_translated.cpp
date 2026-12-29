/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// std::numeric_limits<int> is defined in this translation unit the way libc++
// defines it, so its body is translated, and the analysis computes the shift
// without wrapping: its max() and min() are not INT_MAX and INT_MIN for it. The
// value known from the template argument must not remove the paths after the
// call.
namespace std {

template <class T, int digits>
struct compute_min {
  static constexpr T value = T(T(1) << digits);
};

template <class T>
class numeric_limits;

template <>
class numeric_limits<int> {
  static constexpr int digits = 31;
  static constexpr int min_value = compute_min<int, digits>::value;
  static constexpr int max_value = int(int(~0) ^ min_value);

 public:
  static constexpr int min() { return min_value; }
  static constexpr int max() { return max_value; }
  static constexpr int lowest() { return min(); }
};

} // namespace std

namespace numeric_limits_translated {

void max_then_null_bad() {
  int m = std::numeric_limits<int>::max();
  int* p = nullptr;
  *p = m;
}

int max_of_helper() { return std::numeric_limits<int>::max(); }

void caller_after_helper_bad() {
  int m = max_of_helper();
  int* p = nullptr;
  *p = m;
}

long add_min(int* q) {
  long s = std::numeric_limits<int>::min();
  return s + *q;
}

void min_caller_bad() { add_min(nullptr); }

void lowest_then_null_bad() {
  int m = std::numeric_limits<int>::lowest();
  int* p = nullptr;
  *p = m;
}

} // namespace numeric_limits_translated
