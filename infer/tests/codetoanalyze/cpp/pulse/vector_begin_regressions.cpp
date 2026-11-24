/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <vector>

namespace vector_begin_regressions {

std::vector<int>::iterator find_three(std::vector<int>& values) {
  return std::find(values.begin(), values.end(), 3);
}

// A model-created size condition must not downgrade this caller's report.
int find_interproc_then_push_back_bad(std::vector<int>& values) {
  auto iter = find_three(values);
  if (iter == values.end()) {
    return 0;
  }
  values.push_back(1);
  return *iter;
}

void erase_first_in_callee(std::vector<int>& values) { values.erase(values.begin()); }

int deref_vector_element_after_erase_first_in_callee_bad(std::vector<int>& values) {
  int* saved = &values[1];
  erase_first_in_callee(values);
  return *saved;
}

// Elements before an erased range or position stay valid.
int erase_tail_keep_front_ok(std::vector<int>& values) {
  int& saved = values.front();
  values.erase(values.begin() + 1, values.end());
  return saved;
}

int erase_keeps_earlier_reference_ok(std::vector<int>& values) {
  int* saved = &values[0];
  auto iter = values.begin();
  ++iter;
  values.erase(iter);
  return *saved;
}

int guarded_earlier_reference_ok(std::vector<int>& values) {
  if (values.size() < 2) {
    return 0;
  }
  return erase_keeps_earlier_reference_ok(values);
}

int guarded_front_reference_ok(std::vector<int>& values) {
  if (values.size() < 2) {
    return 0;
  }
  return erase_tail_keep_front_ok(values);
}

} // namespace vector_begin_regressions
