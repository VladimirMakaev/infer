/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace float_conversion {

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

// FN: Pulse knows the operand only by its own computation, which need not be its value at run
// time, so the conversion keeps it as before, and storing a non-integer into an int drops the path
void FN_functional_cast_known_value_bad() {
  double d = 2.5;
  int i = int(d);
  int* p = nullptr;
  if (i == 2) {
    *p = 1;
  }
}

void functional_cast_known_value_ok() {
  double d = 2.5;
  int i = int(d);
  int* p = nullptr;
  if (i != 2) {
    *p = 1;
  }
}

void bool_of_float_bad() {
  double d = 0.5;
  bool b = d;
  int* p = nullptr;
  if (b) {
    *p = 1;
  }
}

void bool_of_float_ok() {
  double d = 0.5;
  bool b = d;
  int* p = nullptr;
  if (!b) {
    *p = 1;
  }
}

void static_cast_bool_of_float_bad() {
  double d = 0.5;
  int i = static_cast<bool>(d);
  int* p = nullptr;
  if (i == 1) {
    *p = 1;
  }
}

void float_condition_bad() {
  double d = 0.5;
  int* p = nullptr;
  if (d) {
    *p = 1;
  }
}

void float_condition_ok() {
  double d = 0.0;
  int* p = nullptr;
  if (d) {
    *p = 1;
  }
}

void negated_float_condition_ok() {
  double d = 0.5;
  int* p = nullptr;
  if (!d && p == nullptr) {
    *p = 1;
  }
}

// FP: the rounding mode is not known, so an inexact conversion of a value that is not shown to be
// an exact integer has any result
void FP_narrowing_to_float_ok() {
  double d = 0.1;
  float f = static_cast<float>(d);
  int* p = nullptr;
  if (f == d) {
    *p = 1;
  }
}

int truncate(double d) { return static_cast<int>(d); }

// FN: the truncation of a value that becomes a constant later is that constant, as before, so
// the path where it is not an integer is dropped
void FN_truncate_in_callee_bad() {
  int* p = nullptr;
  if (truncate(2.5) == 2) {
    *p = 1;
  }
}

void truncate_in_callee_ok() {
  int* p = nullptr;
  if (truncate(2.5) != 2) {
    *p = 1;
  }
}

} // namespace float_conversion
