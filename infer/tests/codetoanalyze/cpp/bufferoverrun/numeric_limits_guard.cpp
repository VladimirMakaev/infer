/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <cstdint>
#include <limits>

namespace numeric_limits_guard {

struct Slice {
  const char* data;
  size_t size;
};

const char* file_name();
size_t file_name_length();

// FP: the bound std::numeric_limits<uint64_t>::max() is not known to this
// analysis, so the guarded arithmetic is reported with an unknown bound; with the
// bound known but not the relation the guard keeps, it would be reported in the
// callers as a likely overflow
bool FP_consume_decimal_ok(Slice* in, uint64_t* val) {
  constexpr uint64_t kMax = std::numeric_limits<uint64_t>::max();
  constexpr char kLastDigit = '0' + static_cast<char>(kMax % 10);
  uint64_t value = 0;
  const unsigned char* start = reinterpret_cast<const unsigned char*>(in->data);
  const unsigned char* end = start + in->size;
  const unsigned char* current = start;
  for (; current != end; ++current) {
    const unsigned char ch = *current;
    if (ch < '0' || ch > '9') {
      break;
    }
    if (value > kMax / 10 || (value == kMax / 10 && ch > kLastDigit)) {
      return false;
    }
    value = (value * 10) + (ch - '0');
  }
  *val = value;
  size_t consumed = current - start;
  in->data += consumed;
  in->size -= consumed;
  return consumed != 0;
}

// the guard above holds for any digits, so 10 * value + digit cannot overflow:
// only the unknown bounds are reported here (FP), never INTEGER_OVERFLOW_L2
bool FP_parse_number_ok(uint64_t* number) {
  Slice rest{file_name(), file_name_length()};
  uint64_t num;
  if (!FP_consume_decimal_ok(&rest, &num)) {
    return false;
  }
  *number = num;
  return true;
}

// the guard misses the last digit: 1844674407370955161 * 10 + 9 overflows
bool consume_decimal_incomplete(Slice* in, uint64_t* val) {
  uint64_t value = 0;
  const unsigned char* start = reinterpret_cast<const unsigned char*>(in->data);
  const unsigned char* end = start + in->size;
  const unsigned char* current = start;
  for (; current != end; ++current) {
    const unsigned char ch = *current;
    if (ch < '0' || ch > '9') {
      break;
    }
    if (value > 1844674407370955161u) {
      return false;
    }
    value = (value * 10) + (ch - '0');
  }
  *val = value;
  return current != start;
}

bool parse_number_incomplete_bad(uint64_t* number) {
  Slice rest{file_name(), file_name_length()};
  uint64_t num;
  if (!consume_decimal_incomplete(&rest, &num)) {
    return false;
  }
  *number = num;
  return true;
}

} // namespace numeric_limits_guard
