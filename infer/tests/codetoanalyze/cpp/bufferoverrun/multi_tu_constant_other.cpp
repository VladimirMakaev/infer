/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "multi_tu_constant.h"

// same name as in multi_tu_constant_use.cpp, another value: each unit has its own
constexpr int kMultiTuLocal = 64;

int multi_tu_other_reads_header_constants() {
  return MultiTuBool<true>::value + MultiTuSizes::kLength + kMultiTuLength +
         kMultiTuConstLength + MultiTuIsSame<char, char>::value;
}

char multi_tu_other_local_Bad() {
  char buf[8] = {};
  return buf[kMultiTuLocal];
}
