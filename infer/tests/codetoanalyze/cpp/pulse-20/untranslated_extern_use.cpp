/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "untranslated/extern_constants.h"

// the constants are defined in untranslated_extern_definition.cpp
namespace untranslated_extern_use {

int extern_value_bad() {
  int* p = nullptr;
  if (untranslated_extern::value == untranslated_extern::mode::first) {
    return *p;
  }
  return 0;
}

int extern_value_ok() {
  int* p = nullptr;
  if (untranslated_extern::value == untranslated_extern::mode::second) {
    return *p;
  }
  return 0;
}

int static_member_bad() {
  int* p = nullptr;
  if (untranslated_extern::holder::member == untranslated_extern::mode::first) {
    return *p;
  }
  return 0;
}

int static_member_ok() {
  int* p = nullptr;
  if (untranslated_extern::holder::member ==
      untranslated_extern::mode::second) {
    return *p;
  }
  return 0;
}

int private_value_bad() {
  int* p = nullptr;
  if (untranslated_extern::private_value == untranslated_extern::mode::first) {
    return *p;
  }
  return 0;
}

int private_value_ok() {
  int* p = nullptr;
  if (untranslated_extern::private_value == untranslated_extern::mode::second) {
    return *p;
  }
  return 0;
}

int integer_bad() {
  int* p = nullptr;
  if (untranslated_extern::int_value == 7) {
    return *p;
  }
  return 0;
}

int integer_ok() {
  int* p = nullptr;
  if (untranslated_extern::int_value == 9) {
    return *p;
  }
  return 0;
}

} // namespace untranslated_extern_use
