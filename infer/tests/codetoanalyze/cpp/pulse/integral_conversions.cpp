/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <cstdint>

namespace integral_conversions {

int get_int();

void negative_to_size_wraps_bad() {
  int x = get_int();
  if (x == -1) {
    std::size_t n = static_cast<std::size_t>(x);
    if (n == SIZE_MAX) {
      int* p = nullptr;
      *p = 1;
    }
  }
}

void negative_to_size_wraps_ok() {
  int x = get_int();
  if (x == -1) {
    std::size_t n = static_cast<std::size_t>(x);
    if (n != SIZE_MAX) {
      int* p = nullptr;
      *p = 1;
    }
  }
}

enum class Wide : std::uintptr_t {};

// a round trip of a pointer through an enum as wide as a pointer keeps the pointer
void wide_enum_round_trip_use_after_delete_bad() {
  int* a = new int;
  Wide w = static_cast<Wide>(reinterpret_cast<std::uintptr_t>(a));
  int* alias = reinterpret_cast<int*>(static_cast<std::uintptr_t>(w));
  delete a;
  *alias = 1;
}

enum class Small : unsigned char {};

// enums are translated as [int] whatever their underlying type, so conversions from and to an
// enum are not modelled: [s] keeps the value 256
void FN_enum_narrowing_wraps_bad() {
  int n = get_int();
  if (n == 256) {
    Small s = static_cast<Small>(n);
    if (s == static_cast<Small>(0)) {
      int* p = nullptr;
      *p = 1;
    }
  }
}

} // namespace integral_conversions
