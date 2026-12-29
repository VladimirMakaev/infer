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
  int* block = new int;
  Address address = static_cast<Address>(reinterpret_cast<uintptr_t>(block));
  int* alias = reinterpret_cast<int*>(static_cast<uintptr_t>(address));
  delete block;
  *alias = 1;
}

// a value above the range of the type, converted after the bound is known

int get_int();

void narrowed_into_byte_after_bound_bad() {
  int x = get_int();
  if (x > 255) {
    Byte b = static_cast<Byte>(x);
    int* p = nullptr;
    *p = static_cast<int>(b);
  }
}

// the specialization for an enumeration is not the one for the type of its
// values

template <class T>
struct Record;

template <>
struct Record<Byte> {
  int* scalar;
};

template <>
struct Record<unsigned char> {
  int* pointer;
};

int read_enum_record(const Record<Byte>& record) { return *record.scalar; }

int read_uchar_record(const Record<unsigned char>& record) {
  return *record.pointer;
}

int enum_record_null_bad() {
  Record<Byte> record{nullptr};
  return read_enum_record(record);
}

int uchar_record_null_bad() {
  Record<unsigned char> record{nullptr};
  return read_uchar_record(record);
}

int enum_record_valid_ok() {
  int x = 0;
  Record<Byte> record{&x};
  return read_enum_record(record);
}

int uchar_record_valid_ok() {
  int x = 0;
  Record<unsigned char> record{&x};
  return read_uchar_record(record);
}

template <class T>
struct Shifted;

template <>
struct Shifted<Byte> {
  int first;
  int* value;
};

template <>
struct Shifted<unsigned char> {
  int* value;
};

int read_shifted_enum(const Shifted<Byte>& shifted) { return *shifted.value; }

int read_shifted_uchar(const Shifted<unsigned char>& shifted) {
  return *shifted.value;
}

int shifted_enum_null_bad() {
  Shifted<Byte> shifted{0, nullptr};
  return read_shifted_enum(shifted);
}

int shifted_uchar_null_bad() {
  Shifted<unsigned char> shifted{nullptr};
  return read_shifted_uchar(shifted);
}

int shifted_uchar_valid_ok() {
  int x = 0;
  Shifted<unsigned char> shifted{&x};
  return read_shifted_uchar(shifted);
}

// values of an unsigned enumeration converted from negative values compare as
// unsigned values

enum class Word : unsigned {};

void equal_converted_words_bad() {
  int lhs = -1;
  int rhs = -1;
  if (static_cast<Word>(lhs) <= static_cast<Word>(rhs)) {
    int* p = nullptr;
    *p = 1;
  }
}

void equal_converted_words_ok() {
  int lhs = -1;
  int rhs = -1;
  if (static_cast<Word>(lhs) > static_cast<Word>(rhs)) {
    int* p = nullptr;
    *p = 1;
  }
}

// a wider value wraps when converted

void wrapped_converted_word_bad() {
  long long value = 4294967296LL;
  if (static_cast<Word>(value) <= static_cast<Word>(0)) {
    int* p = nullptr;
    *p = 1;
  }
}

void wrapped_converted_word_ok() {
  long long value = 4294967296LL;
  if (static_cast<Word>(value) > static_cast<Word>(0)) {
    int* p = nullptr;
    *p = 1;
  }
}

// an enumeration narrower than int compares its converted values

void narrow_converted_bytes_bad() {
  int value = 300;
  if (static_cast<Byte>(value) < static_cast<Byte>(50)) {
    int* p = nullptr;
    *p = 1;
  }
}

void narrow_converted_bytes_ok() {
  int value = 300;
  if (static_cast<Byte>(value) >= static_cast<Byte>(50)) {
    int* p = nullptr;
    *p = 1;
  }
}

void converted_words_control_bad() {
  int* p = nullptr;
  *p = 1;
}

} // namespace enum_underlying_type
