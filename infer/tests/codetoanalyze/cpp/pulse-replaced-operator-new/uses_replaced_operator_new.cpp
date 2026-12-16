/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdint>
#include <memory>
#include <new>

namespace replaced_operator_new {

struct Box {
  int x;
};

// Both defined in replacement.cpp, whose operator new frees recycled_block first.
extern void* recycled_block;
bool same_bits(std::uintptr_t a, std::uintptr_t b);

// What the reference refers to was alive on entry, but the replaced operator new may free it before
// handing out storage, so the new object may be at the same address.

int make_shared_reuses_given_object_bad(const Box& original) {
  auto previous = reinterpret_cast<std::uintptr_t>(&original);
  auto allocated = std::make_shared<Box>();
  const bool same = same_bits(previous, reinterpret_cast<std::uintptr_t>(allocated.get()));
  if (!same) {
    return 0;
  }
  int* crash = nullptr;
  return *crash;
}

int new_reuses_given_object_bad(const Box& original) {
  auto previous = reinterpret_cast<std::uintptr_t>(&original);
  Box* allocated = new Box;
  const bool same = same_bits(previous, reinterpret_cast<std::uintptr_t>(allocated));
  delete allocated;
  if (!same) {
    return 0;
  }
  int* crash = nullptr;
  return *crash;
}

int nothrow_new_reuses_given_object_bad(const Box& original) {
  auto previous = reinterpret_cast<std::uintptr_t>(&original);
  Box* allocated = new (std::nothrow) Box;
  if (allocated == nullptr) {
    return 0;
  }
  const bool same = same_bits(previous, reinterpret_cast<std::uintptr_t>(allocated));
  delete allocated;
  if (!same) {
    return 0;
  }
  int* crash = nullptr;
  return *crash;
}

} // namespace replaced_operator_new
