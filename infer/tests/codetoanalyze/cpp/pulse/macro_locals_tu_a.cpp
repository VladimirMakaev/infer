/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "macro_locals_shared.h"

int lambda_null_capture_tu_a_bad() { return read_through_lambda(nullptr); }

int shadowed_null_outer_tu_a_bad() { return read_shadowed(nullptr); }

int shadowed_valid_outer_tu_a_ok() {
  int value = 0;
  return read_shadowed(&value);
}

int member_initializer_tu_a() { return MacroEntity(0).member; }
