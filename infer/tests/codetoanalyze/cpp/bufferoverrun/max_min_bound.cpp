/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>

namespace max_min_bound {

// std::max and std::min return a reference to one of their arguments, and the
// result is taken as the range between the two values: the comparison that
// picks one of them is lost.
void FP_min_of_constants_in_bounds_ok() {
  int a[10];
  a[std::min(30, 7)] = 0;
}

void max_of_constants_in_bounds_ok() {
  int a[10];
  a[std::max(3, 7)] = 0;
}

void max_of_constants_out_of_bounds_bad() {
  int a[10];
  a[std::max(3, 12)] = 0;
}

struct Range {
  unsigned char lo, hi;
};

unsigned char table[256];

// the index is always in ['a' - 32, 'z' - 32]
void mark_upper_with_max_min(const Range& r) {
  int lo = std::max<int>(r.lo, 'a') - 32;
  int hi = std::min<int>(r.hi, 'z') - 32;
  for (int c = lo; c <= hi; c++) {
    table[c] = 1;
  }
}

void mark_upper_with_conditionals(const Range& r) {
  int lo = (r.lo > 'a' ? r.lo : 'a') - 32;
  int hi = (r.hi < 'z' ? r.hi : 'z') - 32;
  for (int c = lo; c <= hi; c++) {
    table[c] = 1;
  }
}

Range global_range;

// Also, the unsigned char fields of a global are not bounded by 255.
void FP_mark_upper_of_global_range_ok() {
  mark_upper_with_max_min(global_range);
}

void mark_upper_of_global_range_with_conditionals_ok() {
  mark_upper_with_conditionals(global_range);
}

} // namespace max_min_bound
