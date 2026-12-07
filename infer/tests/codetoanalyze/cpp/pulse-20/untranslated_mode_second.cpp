/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// untranslated_mode_first.cpp includes the same header with another value
#define LOCAL_MODE second
#include "untranslated/modes.h"

namespace untranslated_mode_second {

static_assert(untranslated_modes::value == untranslated_modes::mode::second);

int second_mode_bad() {
  int* p = nullptr;
  if (untranslated_modes::value == untranslated_modes::mode::second) {
    return *p;
  }
  return 0;
}

int second_mode_ok() {
  int* p = nullptr;
  if (untranslated_modes::value == untranslated_modes::mode::first) {
    return *p;
  }
  return 0;
}

} // namespace untranslated_mode_second
