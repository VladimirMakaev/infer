/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// untranslated_mode_second.cpp includes the same header with another value
#define LOCAL_MODE first
#include "untranslated/modes.h"

namespace untranslated_mode_first {

static_assert(untranslated_modes::value == untranslated_modes::mode::first);

int first_mode_bad() {
  int* p = nullptr;
  if (untranslated_modes::value == untranslated_modes::mode::first) {
    return *p;
  }
  return 0;
}

int first_mode_ok() {
  int* p = nullptr;
  if (untranslated_modes::value == untranslated_modes::mode::second) {
    return *p;
  }
  return 0;
}

int* only_for_first(untranslated_modes::mode m, int* q) {
  if (m == untranslated_modes::mode::first) {
    return q;
  }
  return nullptr;
}

int first_mode_passed_to_callee_ok() {
  int x = 0;
  return *only_for_first(untranslated_modes::value, &x);
}

} // namespace untranslated_mode_first
