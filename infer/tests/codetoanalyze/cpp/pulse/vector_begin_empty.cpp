/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <vector>

namespace vector_begin_empty {

int default_empty_bad() {
  std::vector<int> values;
  return *values.begin();
}

int cbegin_empty_bad() {
  const std::vector<int> values;
  return *values.cbegin();
}

int after_pop_bad() {
  std::vector<int> values{7};
  values.pop_back();
  return *values.begin();
}

int after_clear_bad() {
  std::vector<int> values{7, 8};
  values.clear();
  return *values.begin();
}

int empty_by_guard_bad(std::vector<int>& values) {
  if (values.empty()) {
    return *values.begin();
  }
  return 0;
}

int empty_by_size_bad(std::vector<int>& values) {
  if (values.size() == 0) {
    return *values.cbegin();
  }
  return 0;
}

int nonempty_ok() {
  std::vector<int> values{7};
  return *values.begin();
}

int cbegin_nonempty_ok() {
  const std::vector<int> values{7};
  return *values.cbegin();
}

int after_pop_nonempty_ok() {
  std::vector<int> values{7, 8};
  values.pop_back();
  return *values.begin();
}

int clear_then_push_ok() {
  std::vector<int> values{7};
  values.clear();
  values.push_back(8);
  return *values.begin();
}

void empty_begin_only_ok() {
  std::vector<int> values;
  auto iter = values.begin();
  (void)iter;
}

int empty_comparison_ok() {
  std::vector<int> values;
  if (values.begin() != values.end()) {
    int* invalid = nullptr;
    return *invalid;
  }
  return 0;
}

int empty_loop_ok() {
  std::vector<int> values;
  int result = 0;
  for (auto it = values.begin(); it != values.end(); ++it) {
    result += *it;
  }
  return result;
}

int known_nonempty_loop_ok() {
  std::vector<int> values{7, 8};
  int result = 0;
  for (auto it = values.begin(); it != values.end(); ++it) {
    result += *it;
  }
  return result;
}

int unknown_loop_ok(std::vector<int>& values) {
  int result = 0;
  for (auto it = values.begin(); it != values.end(); ++it) {
    result += *it;
  }
  return result;
}

int guarded_nonempty_ok(std::vector<int>& values) {
  if (values.empty()) {
    return 0;
  }
  return *values.begin();
}

int guarded_size_ok(const std::vector<int>& values) {
  if (values.size() == 0) {
    return 0;
  }
  return *values.cbegin();
}

int end_tp_bad() {
  std::vector<int> values;
  return *values.end();
}

int growth_tp_bad() {
  std::vector<int> values{7};
  auto it = values.begin();
  values.push_back(8);
  return *it;
}

} // namespace vector_begin_empty
