/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <cstdlib>

extern void __infer_taint_sink(int);

// the clamped result can be the tainted operand
void clamp_tainted_reference_bad() {
  __infer_taint_sink(std::clamp(*std::getenv("LEVEL"), '0', '9'));
}

void clamp_tainted_value_bad() {
  const char level = *std::getenv("LEVEL");
  __infer_taint_sink(std::clamp(level, '0', '9'));
}

void clamp_untainted_ok(char level) {
  __infer_taint_sink(std::clamp(level, '0', '9'));
}
