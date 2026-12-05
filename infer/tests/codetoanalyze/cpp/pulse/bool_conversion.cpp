/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstring>

namespace bool_conversion {

// a conversion to bool gives false or true: whether its operand is non-zero

int of_constant_is_true_ok() {
  bool b = 16;
  if (b != true) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int of_constant_is_true_bad() {
  bool b = static_cast<bool>(16);
  if (b == true) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int of_known_nonzero_variable_ok(int n) {
  if (n == 16) {
    bool b = n;
    if (b != true) {
      int* p = nullptr;
      return *p;
    }
  }
  return 0;
}

int of_zero_variable_bad(int n) {
  bool b = n;
  if (n == 0 && !b) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// the destination holds the converted value of a conditional operator, not that of an arm
int of_conditional_is_true_ok(int x) {
  bool b = x ? 16 : 2;
  if (b != true) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int of_conditional_is_true_bad(int x) {
  bool b = x ? 16 : 2;
  if (b == true) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int static_cast_of_conditional_is_true_ok(int x) {
  bool b = static_cast<bool>(x ? 16 : 2);
  if (b != true) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct Pair {
  int code;
  int* ptr;
};

int global;

// static_cast<bool>(sizeof(...)) is a size of one byte, not of the whole object
int memset_bool_sizeof_keeps_pointer_ok() {
  Pair s{1, &global};
  std::memset(&s, 0, static_cast<bool>(sizeof(s)));
  return *s.ptr;
}

int memset_whole_sizeof_null_pointer_bad() {
  Pair s{1, &global};
  std::memset(&s, 0, sizeof(s));
  return *s.ptr;
}

} // namespace bool_conversion
