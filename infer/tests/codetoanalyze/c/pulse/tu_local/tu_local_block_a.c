/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#define TU_LOCAL_BLOCK_A
#include "tu_local_block.h"

// this file's block calls this file's getter, which returns null
int tu_local_block_wrap_a_in_a_bad(void) { return *tu_local_block_wrap_a(); }

int tu_local_block_wrap_b_in_a_ok(void) { return *tu_local_block_wrap_b(); }
