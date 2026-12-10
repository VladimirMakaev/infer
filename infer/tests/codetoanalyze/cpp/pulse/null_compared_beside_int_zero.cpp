/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A comparison with nullptr records that the pointer may be null only when the
// stored constant is the null pointer, not an integer zero that is equal to it.
// These procedures also compare an integer with zero, before and after the null
// check, and must still report the dereference.

int null_compared_after_int_zero_then_deref_bad(int* p, long n) {
  bool zero = n == 0L;
  if (p == nullptr) {
  }
  return *p + zero;
}

int null_compared_before_int_zero_then_deref_bad(int* p, long n) {
  if (p == nullptr) {
  }
  bool zero = n == 0L;
  return *p + zero;
}

int null_checked_beside_int_zero_ok(int* p, long n) {
  bool zero = n == 0L;
  if (p == nullptr) {
    return zero;
  }
  return *p + zero;
}
