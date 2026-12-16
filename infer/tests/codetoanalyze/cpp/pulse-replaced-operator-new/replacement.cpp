/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdint>
#include <cstdlib>
#include <new>

namespace replaced_operator_new {

void* recycled_block;

bool same_bits(std::uintptr_t a, std::uintptr_t b) {
  if (a == b) {
    return true;
  }
  return false;
}

} // namespace replaced_operator_new

// Frees the block recycled_block holds, then hands out storage that may be that very block.
void* operator new(std::size_t size) {
  if (replaced_operator_new::recycled_block != nullptr) {
    std::free(replaced_operator_new::recycled_block);
    replaced_operator_new::recycled_block = nullptr;
  }
  void* storage = std::malloc(size);
  if (storage == nullptr) {
    throw std::bad_alloc{};
  }
  return storage;
}

void operator delete(void* p) noexcept { std::free(p); }
