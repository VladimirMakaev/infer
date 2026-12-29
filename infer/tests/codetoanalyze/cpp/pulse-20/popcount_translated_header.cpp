/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// stands for a standard library header whose body is translated, as libc++'s
namespace std {
template <class T>
constexpr int popcount(T x) noexcept {
  return __builtin_popcountg(x);
}
} // namespace std

namespace popcount_translated_header {

// the summary of std::popcount relates it to the builtin it calls
int std_popcount_equals_builtin_ok(unsigned x) {
  int v = 0;
  int* p = nullptr;
  if (std::popcount(x) == 3) {
    p = &v;
  }
  if (__builtin_popcountg(x) == 3) {
    return *p;
  }
  return 0;
}

int std_popcount_32_bad(unsigned x) {
  int* p = nullptr;
  if (std::popcount(x) == 32) {
    return *p;
  }
  return 0;
}

int std_popcount_above_32_ok(unsigned x) {
  int* p = nullptr;
  if (std::popcount(x) > 32) {
    return *p;
  }
  return 0;
}

} // namespace popcount_translated_header
