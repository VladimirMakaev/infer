/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Declarations before the include shift every declaration ID of the header in this translation
// unit, compared with macro_locals_tu_a.cpp.
struct UnrelatedRecord {
  int field;
};

int unrelated_local(UnrelatedRecord record) {
  int item = record.field;
  return item + 1;
}

#include "macro_locals_shared.h"

int lambda_null_capture_tu_b_bad() { return read_through_lambda(nullptr); }

int shadowed_null_outer_tu_b_bad() { return read_shadowed(nullptr); }

int shadowed_valid_outer_tu_b_ok() {
  int value = 0;
  return read_shadowed(&value);
}

int member_initializer_tu_b() { return MacroEntity().member; }
