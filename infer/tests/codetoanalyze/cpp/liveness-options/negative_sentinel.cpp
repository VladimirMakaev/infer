/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace negative_sentinel_configured {

int next_int();
unsigned next_unsigned();
float next_float();
bool next_bool();

int minus_one_ok() {
  int value = -1;
  value = next_int();
  return value;
}

int nested_minus_one_ok() {
  int value = -(-(-1));
  value = next_int();
  return value;
}

int positive_ok() {
  int value = 7;
  value = next_int();
  return value;
}

int nested_positive_ok() {
  int value = -(-7);
  value = next_int();
  return value;
}

int cast_minus_one_ok() {
  int value = static_cast<int>(-1);
  value = next_int();
  return value;
}

int minus_two_bad() {
  int value = -2;
  value = next_int();
  return value;
}

int configured_operand_bad() {
  int value = -7;
  value = next_int();
  return value;
}

int double_negative_bad() {
  int value = -(-1);
  value = next_int();
  return value;
}

unsigned unsigned_negative_bad() {
  unsigned value = -1U;
  value = next_unsigned();
  return value;
}

unsigned unsigned_conversion_bad() {
  unsigned value = -1;
  value = next_unsigned();
  return value;
}

unsigned wrapped_positive_ok() {
  unsigned value = -4294967289U;
  value = next_unsigned();
  return value;
}

bool boolean_cast_bad() {
  bool value = static_cast<bool>(-1);
  value = next_bool();
  return value;
}

int dynamic_negative_bad(int input) {
  int value = -input;
  value = next_int();
  return value;
}

int positive_bad() {
  int value = 17;
  value = next_int();
  return value;
}

float floating_negative_bad() {
  float value = -1.0f;
  value = next_float();
  return value;
}

float floating_conversion_bad() {
  float value = -1;
  value = next_float();
  return value;
}

float nan_bad() {
  float value = __builtin_nanf("");
  value = next_float();
  return value;
}

// -1 converted to an enumeration keeps the value it has in the enumeration's
// type, as for an integer target: unsigned values make it a large value
enum class UnsignedKind : unsigned { first, second };
enum class SignedKind : int { first, second };
enum class WideKind : unsigned long long { first, second };
// without a fixed type, values above INT_MAX make the values unsigned int
enum PromotedKind { promoted_first, promoted_last = 0xFFFFFFFFu };
enum PlainKind { plain_none = -1, plain_first };

UnsignedKind next_unsigned_kind();
SignedKind next_signed_kind();
WideKind next_wide_kind();
PromotedKind next_promoted_kind();
PlainKind next_plain_kind();

UnsignedKind unsigned_enum_minus_one_bad() {
  UnsignedKind kind = static_cast<UnsignedKind>(-1);
  kind = next_unsigned_kind();
  return kind;
}

WideKind wide_enum_minus_one_bad() {
  WideKind kind = static_cast<WideKind>(-1);
  kind = next_wide_kind();
  return kind;
}

// in range, and not -1 in the type of the values
PromotedKind promoted_enum_max_bad() {
  PromotedKind kind = static_cast<PromotedKind>(0xFFFFFFFFu);
  kind = next_promoted_kind();
  return kind;
}

SignedKind signed_enum_minus_one_ok() {
  SignedKind kind = static_cast<SignedKind>(-1);
  kind = next_signed_kind();
  return kind;
}

PlainKind plain_enum_minus_one_ok() {
  PlainKind kind = static_cast<PlainKind>(-1);
  kind = next_plain_kind();
  return kind;
}

SignedKind signed_enum_minus_two_bad() {
  SignedKind kind = static_cast<SignedKind>(-2);
  kind = next_signed_kind();
  return kind;
}

} // namespace negative_sentinel_configured
