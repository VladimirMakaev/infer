/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// unrelated definitions before the include give the header's declarations other exporter IDs
int unrelated_first(int x) { return x + 1; }
int unrelated_second(int x) { return x + 2; }
int unrelated_third(int x) { return x + 3; }

#include "shared.h"

int null_input_b_bad() { return rank_test(nullptr); }

int default_null_b_bad() { return default_rank_test(); }

int block_defaults_b_bad() { return two_block_defaults_bad(); }

// a redeclaration that inherits the default written in shared.h
int inherited_default(int value);

int inherited_b_bad() { return inherited_default(); }

int shadowing_fields_b() { return shadowing_fields_bad(); }
