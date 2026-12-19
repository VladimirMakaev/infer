/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

// Each includer has its own copy of these static functions, and of the block
// in each wrapper, which calls the getter of its own includer.

static int tu_local_block_storage;

// null in tu_local_block_a.c only
static int* tu_local_block_get_a(void) {
#ifdef TU_LOCAL_BLOCK_A
  return 0;
#else
  return &tu_local_block_storage;
#endif
}

// null in tu_local_block_b.c only
static int* tu_local_block_get_b(void) {
#ifdef TU_LOCAL_BLOCK_B
  return 0;
#else
  return &tu_local_block_storage;
#endif
}

static int* tu_local_block_wrap_a(void) {
  int* (^block)(void) = ^{
    return tu_local_block_get_a();
  };
  return block();
}

static int* tu_local_block_wrap_b(void) {
  int* (^block)(void) = ^{
    return tu_local_block_get_b();
  };
  return block();
}
