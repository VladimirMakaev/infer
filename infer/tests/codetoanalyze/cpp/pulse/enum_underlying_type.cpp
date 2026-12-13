/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdint>

namespace enum_underlying_type {

enum class Byte : unsigned char { Zero = 0, Max = 255 };
enum class SignedByte : int8_t { Min = -128, Max = 127 };
enum class Address : uintptr_t {};

Byte get_byte();
SignedByte get_signed_byte();

// values of an enumeration have the range of its underlying type

void byte_above_range_ok() {
  if (static_cast<int>(get_byte()) > 255) {
    int* p = nullptr;
    *p = 1;
  }
}

void byte_in_range_bad() {
  if (static_cast<int>(get_byte()) == 255) {
    int* p = nullptr;
    *p = 1;
  }
}

void signed_byte_below_range_ok() {
  if (static_cast<int>(get_signed_byte()) < -128) {
    int* p = nullptr;
    *p = 1;
  }
}

void signed_byte_negative_bad() {
  if (static_cast<int>(get_signed_byte()) < 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// a constant converted to an enumeration takes the value of its underlying type

void constant_wraps_to_byte_bad() {
  Byte b = static_cast<Byte>(300);
  if (b == static_cast<Byte>(44)) {
    int* p = nullptr;
    *p = 1;
  }
}

void constant_wraps_to_signed_byte_bad() {
  SignedByte s = static_cast<SignedByte>(200);
  if (static_cast<int>(s) == -56) {
    int* p = nullptr;
    *p = 1;
  }
}

void constant_in_range_ok() {
  Byte b = static_cast<Byte>(200);
  if (static_cast<int>(b) != 200) {
    int* p = nullptr;
    *p = 1;
  }
}

// an enumeration as wide as a pointer keeps the pointer

void address_round_trip_then_use_after_delete_bad() {
  int* allocation = new int;
  Address address = static_cast<Address>(reinterpret_cast<uintptr_t>(allocation));
  int* alias = reinterpret_cast<int*>(static_cast<uintptr_t>(address));
  delete allocation;
  *alias = 1;
}

// a value above the range of the underlying type, converted after the bound is known

int get_int();

void narrowed_into_byte_after_bound_bad() {
  int x = get_int();
  if (x > 255) {
    Byte b = static_cast<Byte>(x);
    int* p = nullptr;
    *p = static_cast<int>(b);
  }
}

} // namespace enum_underlying_type
