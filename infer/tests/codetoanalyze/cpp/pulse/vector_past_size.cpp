/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <vector>

namespace vector_past_size {

// Element accesses are not checked against the size the vector model tracks:
// only a position that comes from end() is known to be past the end, so these
// reads past the last element are missed.
int FN_iterator_advanced_to_size_read_bad() {
  std::vector<int> v;
  v.push_back(1);
  auto it = v.begin();
  ++it;
  return *it;
}

int FN_iterator_past_pop_back_read_bad() {
  std::vector<int> v;
  v.push_back(1);
  v.push_back(2);
  auto it = v.begin();
  ++it;
  v.pop_back();
  return *it;
}

int FN_index_past_size_read_bad() {
  std::vector<int> v;
  v.push_back(1);
  return v[1];
}

// the pushes and pop_back() of FN_iterator_past_pop_back_read_bad, then a read
// through a fresh end(): reported
int end_after_pop_back_read_bad() {
  std::vector<int> v;
  v.push_back(1);
  v.push_back(2);
  v.pop_back();
  return *v.end();
}

int iterator_survives_pop_back_ok() {
  std::vector<int> v;
  v.push_back(1);
  v.push_back(2);
  auto it = v.begin();
  v.pop_back();
  return *it;
}

int index_within_size_read_ok() {
  std::vector<int> v;
  v.push_back(1);
  return v[0];
}

} // namespace vector_past_size
