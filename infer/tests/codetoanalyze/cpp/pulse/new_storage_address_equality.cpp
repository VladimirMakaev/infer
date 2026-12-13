/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <cstdint>
#include <cstdlib>
#include <new>

// The address of storage allocated during a call can equal a value that the
// caller passed: a number saved from a block that the caller freed, or storage
// that a replacement allocator hands out. The equality stays possible.

namespace new_storage_address_equality {

bool same_number(std::uintptr_t a, std::uintptr_t b) {
  if (a == b) {
    return true;
  }
  return false;
}

bool same_pointer(const void* a, const void* b) {
  if (a == b) {
    return true;
  }
  return false;
}

int saved_number_equals_new_block_bad(std::uintptr_t address) {
  void* p = std::malloc(32);
  if (!p) {
    return 0;
  }
  const bool equal = same_number(address, reinterpret_cast<std::uintptr_t>(p));
  std::free(p);
  if (equal) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

struct Cell {
  int x;
  int y;
};

alignas(Cell) unsigned char arena[sizeof(Cell)];
bool arena_in_use;

int given_storage_equals_new_object_bad(const void* storage) {
  const Cell* c = new Cell{1, 2};
  const bool equal = same_pointer(storage, c);
  delete c;
  if (equal) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int pass_storage_of_replacement_allocator_bad() {
  return given_storage_equals_new_object_bad(arena);
}

} // namespace new_storage_address_equality

// a replacement allocator that hands out [arena] once
void* operator new(std::size_t size) {
  if (!new_storage_address_equality::arena_in_use &&
      size == sizeof(new_storage_address_equality::Cell)) {
    new_storage_address_equality::arena_in_use = true;
    return new_storage_address_equality::arena;
  }
  throw std::bad_alloc();
}

void operator delete(void* p) noexcept {
  if (p == new_storage_address_equality::arena) {
    new_storage_address_equality::arena_in_use = false;
  }
}
