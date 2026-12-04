/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <cstdlib>

extern int __infer_taint_source();
extern void __infer_taint_sink(int);

// taint follows the unknown-call policy: from the references, not the values
void clamp_tainted_reference_bad() {
  const char* level = std::getenv("LEVEL");
  if (level != nullptr) {
    __infer_taint_sink(std::clamp(*level, '0', '9'));
  }
}

void FN_clamp_tainted_value_bad() {
  const char* level = std::getenv("LEVEL");
  if (level != nullptr) {
    const char value = *level;
    __infer_taint_sink(std::clamp(value, '0', '9'));
  }
}

void FN_clamp_selected_tainted_input_bad() {
  const int v = __infer_taint_source();
  if (0 <= v && v <= 20) {
    __infer_taint_sink(std::clamp(v, 0, 20));
  }
}

// the result cannot be the tainted operand
void clamp_tainted_input_below_bounds_ok() {
  const int v = __infer_taint_source();
  if (v < 0) {
    __infer_taint_sink(std::clamp(v, 10, 20));
  }
}

void clamp_tainted_input_equal_bounds_ok() {
  const int v = __infer_taint_source();
  __infer_taint_sink(std::clamp(v, 10, 10));
}

void clamp_tainted_input_at_lower_bound_ok() {
  const int v = __infer_taint_source();
  if (v <= 10) {
    __infer_taint_sink(std::clamp(v, 10, 20));
  }
}

void clamp_tainted_input_at_upper_bound_ok() {
  const int v = __infer_taint_source();
  if (v >= 20) {
    __infer_taint_sink(std::clamp(v, 10, 20));
  }
}

void clamp_tainted_unselected_bound_ok() {
  const int hi = __infer_taint_source();
  if (hi > 10 && hi < 1000) {
    __infer_taint_sink(std::clamp(5, 0, hi));
  }
}

void clamp_untainted_ok(char level) {
  __infer_taint_sink(std::clamp(level, '0', '9'));
}
