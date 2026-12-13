/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace bool_conversion {

// a conversion to bool gives 0 or 1, whether the operand is a literal or a
// computed value

int literal_two_bad() {
  bool b = 2;
  if (b == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int functional_cast_complement_bad() {
  int r = ~bool(256);
  if (r == -2) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int static_cast_complement_byte_bad() {
  unsigned char v = ~static_cast<bool>(256);
  if (v == 254) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int mixed_bool_bad() {
  bool from_literal = 2;
  int value = 2;
  bool from_variable = value;
  if (from_literal == from_variable) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int mixed_bool_ok() {
  bool from_literal = 2;
  int value = 2;
  bool from_variable = value;
  if (from_literal != from_variable) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

template <int N>
bool substituted_literal() {
  return N;
}

int substituted_literal_mixed_bad() {
  bool a = substituted_literal<2>();
  bool b = 2;
  if (a == b) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int substituted_literal_mixed_ok() {
  bool a = substituted_literal<2>();
  bool b = 2;
  if (a != b) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int widened_literal_mixed_bad() {
  bool a = static_cast<__int128>(2);
  bool b = 2;
  if (a == b) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int widened_literal_mixed_ok() {
  bool a = static_cast<__int128>(2);
  bool b = 2;
  if (a != b) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// the whole operand is converted, also when its parts initialize the
// destination themselves

int ternary_cast_mixed_bad(int flag) {
  bool a = static_cast<bool>(flag ? 2 : 3);
  bool b = 2;
  if (a == b) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int ternary_cast_mixed_ok(int flag) {
  bool a = static_cast<bool>(flag ? 2 : 3);
  bool b = 2;
  if (a != b) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

bool bool_of_ternary(int flag) { return flag ? 2 : 3; }

int returned_ternary_bad() {
  if (bool_of_ternary(5) == true) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int returned_ternary_ok(int flag) {
  if (bool_of_ternary(flag) != true) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int array_element_cast_bad(int flag) {
  bool values[2] = {static_cast<bool>(flag ? 2 : 3), true};
  if (values[0] == values[1]) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int array_element_cast_ok(int flag) {
  bool values[2] = {static_cast<bool>(flag ? 2 : 3), true};
  if (values[0] != values[1]) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// the conversion is evaluated after the operands sequenced before it

int sequenced_shift_bad() {
  int n = 0;
  int value = (n = 1) << static_cast<bool>(n);
  if (value == 2) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int sequenced_shift_ok() {
  int n = 0;
  int value = (n = 1) << static_cast<bool>(n);
  if (value != 2) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int set_pointer_and_return_zero(int** out, int* value) {
  *out = value;
  return 0;
}

int sequenced_call_shift_bad() {
  int value = 1;
  int* p = &value;
  return set_pointer_and_return_zero(&p, nullptr) << static_cast<bool>(*p);
}

int sequenced_call_shift_ok() {
  int value = 1;
  int* p = nullptr;
  return set_pointer_and_return_zero(&p, &value) << static_cast<bool>(*p);
}

int sequenced_subscript_bad() {
  int values[2] = {1, 2};
  int* p = values;
  return (p = nullptr, values)[static_cast<bool>(*p)];
}

int sequenced_subscript_ok() {
  int values[2] = {1, 2};
  int* p = nullptr;
  return (p = values)[static_cast<bool>(*p)];
}

struct PointerAndBool {
  int* p;
  bool b;
};

PointerAndBool sequenced_list_bad() {
  static int value = 1;
  int* p = &value;
  return {p = nullptr, static_cast<bool>(*p)};
}

PointerAndBool sequenced_list_ok() {
  static int value = 1;
  int* p = nullptr;
  return {p = &value, static_cast<bool>(*p)};
}

enum Narrow : unsigned char { Zero };

// the operand is 0 in C++, but the frontend does not narrow it to the
// underlying type: the conversion keeps that value, so [b != 1] stays open and
// [b == 1] false
int enum_wraps_to_zero_bad() {
  bool b = (Narrow)256;
  if (b != 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int enum_wraps_to_zero_ok() {
  bool b = (Narrow)256;
  if (b == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// bool_stale_value_compare: [a] is 1 in C++ ((Narrow)258 is 2). The frontend
// computes 258 for the constant, which is not a multiple of 256, so it is not 0
// whatever the underlying type: [a] is 1, as is [c]
int bool_stale_value_compare_mixed_eq_bad() {
  bool a = (Narrow)258;
  int v = 258;
  bool c = v;
  if (a == c) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int bool_stale_value_compare_mixed_ne_ok() {
  bool a = (Narrow)258;
  int v = 258;
  bool c = v;
  if (a != c) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// the analyses take an enumeration as [int], so a value converted to it is not
// narrowed to the underlying type: the conversion of an enumeration to bool
// keeps the value, here 256, which is nonzero exactly when 1 is not
int enum_variable_wraps_to_zero_bad() {
  int v = 256;
  bool b = (Narrow)v;
  if (b != 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int enum_variable_wraps_to_zero_ok() {
  int v = 256;
  bool b = (Narrow)v;
  if (b == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int enum_static_cast_wraps_to_zero_bad() {
  int x = 256;
  Narrow n = static_cast<Narrow>(x);
  bool b = static_cast<bool>(n);
  if (b != 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int enum_static_cast_wraps_to_zero_ok() {
  int x = 256;
  Narrow n = static_cast<Narrow>(x);
  bool b = static_cast<bool>(n);
  if (b == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int pointer_and_integer_agree_ok() {
  int obj = 0;
  bool left = &obj;
  int two = 2;
  bool right = two;
  if (left != right) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int pointer_and_integer_agree_bad() {
  int obj = 0;
  bool left = &obj;
  int two = 2;
  bool right = two;
  if (left == right) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct Holder {
  int* ptr;
  bool has() const { return ptr; }
};

int pointer_getter_guard_ok(const Holder& h) {
  if (h.has()) {
    return *h.ptr;
  }
  return 0;
}

} // namespace bool_conversion
