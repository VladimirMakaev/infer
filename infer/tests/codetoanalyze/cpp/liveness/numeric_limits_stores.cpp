/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <limits>

// a dead store of a limit is a dead store of a call result, even when the
// limit is a sentinel value such as 0
namespace numeric_limits_stores {

int next_int();
unsigned next_unsigned();
bool next_bool();

int signed_max_bad() {
  int value = std::numeric_limits<int>::max();
  value = next_int();
  return value;
}

int signed_min_bad() {
  int value = std::numeric_limits<int>::min();
  value = next_int();
  return value;
}

int signed_lowest_bad() {
  int value = std::numeric_limits<int>::lowest();
  value = next_int();
  return value;
}

unsigned unsigned_max_bad() {
  unsigned value = std::numeric_limits<unsigned>::max();
  value = next_unsigned();
  return value;
}

unsigned unsigned_min_bad() {
  unsigned value = std::numeric_limits<unsigned>::min();
  value = next_unsigned();
  return value;
}

unsigned unsigned_lowest_bad() {
  unsigned value = std::numeric_limits<unsigned>::lowest();
  value = next_unsigned();
  return value;
}

bool bool_max_bad() {
  bool value = std::numeric_limits<bool>::max();
  value = next_bool();
  return value;
}

bool bool_min_bad() {
  bool value = std::numeric_limits<bool>::min();
  value = next_bool();
  return value;
}

bool bool_lowest_bad() {
  bool value = std::numeric_limits<bool>::lowest();
  value = next_bool();
  return value;
}

unsigned discarded_reset_bad(unsigned count, bool reset) {
  if (reset) {
    count = std::numeric_limits<unsigned>::lowest();
  }
  return next_unsigned();
}

// a literal 0 is still taken for a sentinel
unsigned literal_zero_ok() {
  unsigned value = 0;
  value = next_unsigned();
  return value;
}

} // namespace numeric_limits_stores
