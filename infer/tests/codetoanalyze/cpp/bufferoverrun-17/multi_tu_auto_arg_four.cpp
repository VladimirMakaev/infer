/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#define MULTI_TU_AUTO_INDEX 4
#include "multi_tu_auto_arg.h"

int multi_tu_enum_arg_four_Bad() {
  int a[2] = {};
  if (MultiTuEnumArg<MultiTuLocalEnum::tag>::value == 4) {
    return a[4];
  }
  return 0;
}

int multi_tu_enum_arg_four_Ok() {
  int a[2] = {};
  if (MultiTuEnumArg<MultiTuLocalEnum::tag>::value == 0) {
    return a[4];
  }
  return 0;
}

int multi_tu_null_arg_four_Bad() {
  int a[2] = {};
  if (MultiTuNullArg<static_cast<MultiTuLocalType*>(nullptr)>::value == 4) {
    return a[4];
  }
  return 0;
}

int multi_tu_null_arg_four_Ok() {
  int a[2] = {};
  if (MultiTuNullArg<static_cast<MultiTuLocalType*>(nullptr)>::value == 0) {
    return a[4];
  }
  return 0;
}

int multi_tu_typed_null_int_Bad() {
  int a[2] = {};
  if (MultiTuTypedNull<static_cast<int*>(nullptr)>::value == 4) {
    return a[4];
  }
  return 0;
}

int multi_tu_typed_null_int_Ok() {
  int a[2] = {};
  if (MultiTuTypedNull<static_cast<int*>(nullptr)>::value == 1) {
    return a[4];
  }
  return 0;
}
