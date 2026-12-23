/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#define MULTI_TU_UNDERLYING int
#define MULTI_TU_WIDTH 4
#include "multi_tu_enum_type.h"

int multi_tu_enum_type_four_Bad() {
  int a[2] = {};
  if (MultiTuWidth<MultiTuLocalEnum>::value == 4) {
    return a[4];
  }
  return 0;
}

int multi_tu_enum_type_four_Ok() {
  int a[2] = {};
  if (MultiTuWidth<MultiTuLocalEnum>::value == 1) {
    return a[4];
  }
  return 0;
}
