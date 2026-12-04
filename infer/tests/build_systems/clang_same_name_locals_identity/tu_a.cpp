/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "shared.h"

int null_input_a_bad() { return rank_test(nullptr); }

int valid_input_a_ok() {
  int value = 0;
  return rank_test(&value);
}

// this unit uses the default argument only in a global initializer
int default_null_a_bad = default_rank_test();

int shared_live = 0;

int block_defaults_a_bad() { return two_block_defaults_bad(); }

int inherited_a_bad() { return inherited_default(); }

int shadowing_fields_a() { return shadowing_fields_bad(); }
