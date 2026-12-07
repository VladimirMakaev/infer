/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "extern_private_definition.h"
#include "untranslated/extern_constants.h"

// the only definitions, used from untranslated_extern_use.cpp too
namespace untranslated_extern {
constexpr mode value = mode::first;
constexpr mode holder::member = mode::first;
constexpr int int_value = 7;
} // namespace untranslated_extern

namespace untranslated_extern_definition {

int defined_value_bad() {
  int* p = nullptr;
  if (untranslated_extern::value == untranslated_extern::mode::first) {
    return *p;
  }
  return 0;
}

int defined_value_ok() {
  int* p = nullptr;
  if (untranslated_extern::value == untranslated_extern::mode::second) {
    return *p;
  }
  return 0;
}

int defined_private_value_bad() {
  int* p = nullptr;
  if (untranslated_extern::private_value == untranslated_extern::mode::first) {
    return *p;
  }
  return 0;
}

} // namespace untranslated_extern_definition
