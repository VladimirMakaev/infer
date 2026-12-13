/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace bool_conversion {

// a constant converted to bool is 0 or 1: [b] is 1
int literal_two_bad() {
  bool b = 2;
  if (b == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

enum Narrow : unsigned char { Zero };

// the operand is 0 in C++, but the frontend does not narrow it to the
// underlying type: it is not folded, so [b != 1] stays open and [b == 1] false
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

} // namespace bool_conversion
