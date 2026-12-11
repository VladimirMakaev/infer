/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <vector>

namespace vector_empty_companion {

struct Payload {
  int value;
};

bool should_fill();
bool should_reset();

// A vector is filled only on the path that also makes its companion pointer
// non-null, so loops over the vector never run with a null companion.

int plain_condition_ok(Payload& payload) {
  std::vector<int> values;
  Payload* companion = nullptr;
  if (should_fill()) {
    values.push_back(1);
    companion = &payload;
  }
  int sum = 0;
  for (int value : values) {
    sum += value + companion->value;
  }
  for (auto it = values.begin(); it != values.end(); ++it) {
    sum += *it + companion->value;
  }
  return sum;
}

int overridden_condition_ok(Payload& payload) {
  bool fill = should_fill();
  if (should_reset()) {
    fill = false;
  }
  std::vector<int> values;
  Payload* companion = nullptr;
  if (fill) {
    values.push_back(1);
    companion = &payload;
  }
  int sum = 0;
  for (int value : values) {
    sum += value + companion->value;
  }
  for (auto it = values.begin(); it != values.end(); ++it) {
    sum += *it + companion->value;
  }
  return sum;
}

int if_else_join_ok(Payload& payload) {
  std::vector<int> values;
  Payload* companion;
  if (should_fill()) {
    values.push_back(1);
    companion = &payload;
  } else {
    companion = nullptr;
  }
  int sum = 0;
  for (int value : values) {
    sum += value + companion->value;
  }
  for (auto it = values.begin(); it != values.end(); ++it) {
    sum += *it + companion->value;
  }
  return sum;
}

void fill_unless_skipped(std::vector<int>& values,
                         Payload*& companion,
                         Payload& payload) {
  if (!should_fill()) {
    return;
  }
  values.push_back(1);
  companion = &payload;
}

int early_return_join_ok(Payload& payload) {
  std::vector<int> values;
  Payload* companion = nullptr;
  fill_unless_skipped(values, companion, payload);
  int sum = 0;
  for (int value : values) {
    sum += value + companion->value;
  }
  for (auto it = values.begin(); it != values.end(); ++it) {
    sum += *it + companion->value;
  }
  return sum;
}

// Controls.

int flag_only_ok(Payload& payload) {
  bool fill = should_fill();
  Payload* companion = nullptr;
  if (fill) {
    companion = &payload;
  }
  if (fill) {
    return companion->value;
  }
  return 0;
}

int nonempty_live_companion_ok(Payload& payload) {
  std::vector<int> values{1};
  Payload* companion = &payload;
  int sum = 0;
  for (int value : values) {
    sum += value + companion->value;
  }
  for (auto it = values.begin(); it != values.end(); ++it) {
    sum += *it + companion->value;
  }
  return sum;
}

int null_companion_outside_loop_bad(Payload& payload) {
  std::vector<int> values;
  Payload* companion = nullptr;
  if (should_fill()) {
    values.push_back(1);
    companion = &payload;
  }
  return static_cast<int>(values.size()) + companion->value;
}

int nonempty_null_companion_in_loop_bad() {
  std::vector<int> values{1};
  Payload* companion = nullptr;
  int sum = 0;
  for (int value : values) {
    sum += value + companion->value;
  }
  return sum;
}

} // namespace vector_empty_companion
