/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <cstdint>

// a custom allocator (here through the alloc pattern) may hand out blocks of a
// fixed-address arena on a target with RAM at low addresses: unlike a block
// from malloc or new, its block can be at a small address
void* open_session_in_arena(size_t size);
void close_session_in_arena(void* p);

namespace special_pointer_arena {

void arena_block_at_small_integer_address_bad() {
  void* p = open_session_in_arena(16);
  if (reinterpret_cast<uintptr_t>(p) == 0x100) {
    int* q = nullptr;
    *q = 1;
  }
  close_session_in_arena(p);
}

void arena_block_at_small_pointer_constant_bad() {
  void* p = open_session_in_arena(16);
  if (p == reinterpret_cast<void*>(0x100)) {
    int* q = nullptr;
    *q = 1;
  }
  close_session_in_arena(p);
}

} // namespace special_pointer_arena
