/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace float_literal_conversion {

void static_cast_truncates_bad() {
  int i = static_cast<int>(2.5);
  int* p = nullptr;
  if (i == 2) {
    *p = 1;
  }
}

void static_cast_truncates_ok() {
  int i = static_cast<int>(2.5);
  int* p = nullptr;
  if (i != 2) {
    *p = 1;
  }
}

void functional_cast_truncates_bad() {
  int i = int(-3.5);
  int* p = nullptr;
  if (i == -3) {
    *p = 1;
  }
}

void bool_of_literal_bad() {
  bool b = 0.5;
  int* p = nullptr;
  if (b) {
    *p = 1;
  }
}

void bool_of_literal_ok() {
  bool b = 0.5;
  int* p = nullptr;
  if (!b) {
    *p = 1;
  }
}

// FN: the range of wchar_t depends on the target and its options, so a literal
// converted to it is not folded, and storing 2.5 drops the path
void FN_wchar_of_literal_bad() {
  wchar_t w = static_cast<wchar_t>(2.5);
  int* p = nullptr;
  if (w == 2) {
    *p = 1;
  }
}

// a literal converted to an integer inside a conversion to a floating type is
// not folded, as that conversion is not rounded: 16777219 is 16777220 as float
void static_cast_round_trip_bad() {
  int* p = nullptr;
  if (static_cast<int>(static_cast<float>(static_cast<int>(3.5) + 16777216)) >
      16777219) {
    *p = 1;
  }
}

void static_cast_round_trip_ok() {
  int* p = nullptr;
  if (static_cast<int>(static_cast<float>(static_cast<int>(3.5) + 16777216)) <=
      16777219) {
    *p = 1;
  }
}

// the conversion of a value that is not a literal is not modelled: an explicit
// conversion to an integer type keeps assuming that the value is an integer
void static_cast_keeps_integer_assumption_ok(double d) {
  int* p = nullptr;
  if (static_cast<int>(d) != 0 && d > 0 && d < 1) {
    *p = 1;
  }
}

} // namespace float_literal_conversion
