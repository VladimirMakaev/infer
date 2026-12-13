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

// The address of storage created during a call can equal a value that the
// caller passed: a number saved from a block that the caller freed or from an
// earlier frame, or storage that a replacement allocator hands out. The
// equality stays possible, also when the comparison then writes through the
// new storage.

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

bool same_number_then_write(std::uintptr_t a, std::uintptr_t b) {
  if (a != b) {
    return false;
  }
  *reinterpret_cast<int*>(b) = 17;
  return true;
}

int saved_number_equals_written_new_block_bad(std::uintptr_t address) {
  void* p = std::malloc(32);
  if (!p) {
    return 0;
  }
  const bool equal =
      same_number_then_write(address, reinterpret_cast<std::uintptr_t>(p));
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

int saved_number_equals_local_member_bad(std::uintptr_t address) {
  Cell c{1, 2};
  if (same_number(address, reinterpret_cast<std::uintptr_t>(&c.y))) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int saved_number_equals_written_local_member_bad(std::uintptr_t address) {
  Cell c{1, 2};
  if (same_number_then_write(address, reinterpret_cast<std::uintptr_t>(&c.y))) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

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

bool same_pointer_then_write(const void* a, int* b) {
  if (a != b) {
    return false;
  }
  *b = 17;
  return true;
}

int given_storage_equals_written_new_object_bad(const void* storage) {
  int* b = new int{42};
  const bool equal = same_pointer_then_write(storage, b);
  delete b;
  if (equal) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// the storage that the replacement allocator below hands out next: the two
// callees above report the equal case themselves
int pass_storage_of_replacement_allocator() {
  return given_storage_equals_new_object_bad(arena) +
         given_storage_equals_written_new_object_bad(arena);
}

} // namespace new_storage_address_equality

// a replacement allocator that hands out [arena] once
void* operator new(std::size_t size) {
  if (!new_storage_address_equality::arena_in_use && size > 0 &&
      size <= sizeof(new_storage_address_equality::arena)) {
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
