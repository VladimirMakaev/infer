/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdint>

// A byte written at an offset into zero union storage changes the bit-fields that straddle it.
namespace union_zero_storage_bitfield_offset {

union Window {
  struct Straddles {
    std::uint64_t first : 17;
    std::uint64_t second : 31;
    std::uint64_t third : 15;
  } fields;
  std::uint64_t raw;
  Window() : raw(0) {}
};

int bitfield_after_byte_offset_bad() {
  Window zero;
  Window w(zero);
  auto* b = reinterpret_cast<unsigned char*>(&w.raw);
  *(b + 4) = 1;
  if (w.fields.second) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int bitfield_of_copied_zero_storage_ok() {
  Window zero;
  Window w(zero);
  if (w.fields.second) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

} // namespace union_zero_storage_bitfield_offset
