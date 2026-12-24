/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Known false positive. The difference of two unsigned values is unsigned, so
// it is never below 0u. Pulse prunes `(unsigned)a < 0u` but not the same test
// on `(unsigned)a - (unsigned)b`. The FP_ row disappears when Pulse keeps the
// non-negativity of an unsigned subtraction; the _bad control, whose path is
// feasible (a == b), must keep reporting. Each operand has its own reader: two
// calls to one unknown function return the same value.

namespace unsigned_difference_sign {

unsigned char unknown_minuend();
unsigned char unknown_subtrahend();

void FP_unsigned_difference_below_zero_ok() {
  unsigned char a = unknown_minuend();
  unsigned char b = unknown_subtrahend();
  if (((unsigned)a) - ((unsigned)b) < 0u) {
    int* p = nullptr;
    *p = 42;
  }
}

void unsigned_value_below_zero_ok() {
  unsigned char a = unknown_minuend();
  if (((unsigned)a) < 0u) {
    int* p = nullptr;
    *p = 42;
  }
}

void unsigned_difference_below_one_bad() {
  unsigned char a = unknown_minuend();
  unsigned char b = unknown_subtrahend();
  if (((unsigned)a) - ((unsigned)b) < 1u) {
    int* p = nullptr;
    *p = 42;
  }
}

} // namespace unsigned_difference_sign
