/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// since C++20, a signed left shift is defined and wraps into the sign bit

int shift_into_sign_bit_bad() {
  __int128 value = 1;
  int amount = 127;
  if ((value << amount) < 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int shift_into_sign_bit_ok() {
  __int128 value = 1;
  int amount = 127;
  if ((value << amount) >= 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}
