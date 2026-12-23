/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "multi_tu_constant.h"

// multi_tu_constant_other.cpp, captured with this file, defines the same header constants and a
// constant with this file's name but another value. The values here come from this unit.

constexpr int kMultiTuLocal = 4;

void multi_tu_static_constexpr_member_Ok() {
  char buf[4];
  for (int i = 0; i < 3 + MultiTuBool<true>::value; i++) {
    buf[i] = 0;
  }
}

void multi_tu_static_const_member_Ok() {
  char buf[4];
  for (int i = 0; i < MultiTuSizes::kLength; i++) {
    buf[i] = 0;
  }
}

void multi_tu_namespace_constexpr_Ok() {
  char buf[4];
  for (int i = 0; i < kMultiTuLength; i++) {
    buf[i] = 0;
  }
}

char multi_tu_local_constant_Ok() {
  char buf[8] = {};
  return buf[kMultiTuLocal];
}

static char multi_tu_open(int port, const MultiTuString& bind_address = "") {
  return bind_address.data[port];
}

// the string built from the default argument copies through the fast path only
char multi_tu_string_default_argument_Ok() { return multi_tu_open(0); }

char multi_tu_member_default_argument_Ok(MultiTuEventLog& log) { return log.emit("stop"); }

char multi_tu_string_default_argument_Bad() { return multi_tu_open(8); }

char multi_tu_static_const_member_index_Bad() {
  char buf[4] = {};
  return buf[MultiTuSizes::kLength];
}

char multi_tu_local_constant_Bad() {
  char buf[8] = {};
  return buf[kMultiTuLocal + 4];
}

// A namespace-scope const that is not constexpr keeps one initializer for the
// capture: an extern declaration of another unit may read it. The other unit's
// initializer is kept here, so the bound is unknown.
void FP_multi_tu_namespace_const_Ok() {
  char buf[4];
  for (int i = 0; i < kMultiTuConstLength; i++) {
    buf[i] = 0;
  }
}
