/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <initializer_list>
#include <span>

namespace initializer_list_span {

// 62 elements: as many as Pulse tracks once the list itself is counted (pulse-recency-limit), so
// making the list must not drop the first of them
#define TIMES8(x) x, x, x, x, x, x, x, x
#define TIMES61(x) TIMES8(x), TIMES8(x), TIMES8(x), TIMES8(x), TIMES8(x), TIMES8(x), TIMES8(x), \
                   x, x, x, x, x

int span_first_of_62_bad() {
  int i = 1;
  std::initializer_list<int*> l = {nullptr, TIMES61(&i)};
  std::span<int* const> s(l.begin(), l.size());
  return *s[0];
}

int span_first_of_62_ok() {
  int i = 1;
  std::initializer_list<int*> l = {&i, TIMES61(&i)};
  std::span<int* const> s(l.begin(), l.size());
  if (!s[0]) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

} // namespace initializer_list_span
