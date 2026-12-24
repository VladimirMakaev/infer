/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <vector>

// Known false positives. Inferbo models resize(n) and the vector(n, v)
// constructor but not assign(n, v) or resize(n, v), so the library bodies of
// those calls decide the size of a local vector, and an index into it is
// reported against an unknown size ([0, +oo] with this libc++). The FP_ rows
// disappear when both calls set the size; the _Bad control, which indexes one
// past the assigned size, must keep reporting.

int FP_assign_count_then_index_Ok() {
  std::vector<int> v;
  v.assign(4, 0);
  return v[3];
}

int FP_resize_with_value_then_index_Ok() {
  std::vector<int> v;
  v.resize(4, 0);
  return v[3];
}

int resize_then_index_Good() {
  std::vector<int> v;
  v.resize(4);
  return v[3];
}

int assign_count_then_index_past_end_Bad() {
  std::vector<int> v;
  v.assign(4, 0);
  return v[4];
}
