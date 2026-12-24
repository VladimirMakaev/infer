/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <cstddef>
#include <vector>

// Known false positives. Inferbo keeps no relation between a vector's size and
// an index: after `if (index >= v.size()) v.resize(index + 1);` the index is
// in bounds on both paths, and after a resize to one of two sizes a loop
// bounded by size() stays in bounds, but both accesses are reported. The FP_
// rows disappear when the size keeps its relation to the index; the _Bad
// control, which resizes one element short, must keep reporting.

int FP_grow_to_index_then_access_Ok(std::vector<int>& v, size_t index) {
  if (index >= v.size()) {
    v.resize(index + 1);
  }
  return v[index];
}

void FP_loop_below_size_after_joined_resize_Ok(bool wide) {
  std::vector<int> v;
  v.resize(wide ? 16 : 15);
  for (size_t i = 0; i < v.size(); ++i) {
    v[i] = 1;
  }
}

int grow_to_one_short_then_access_Bad(std::vector<int>& v, size_t index) {
  if (index >= v.size()) {
    v.resize(index);
  }
  return v[index];
}
