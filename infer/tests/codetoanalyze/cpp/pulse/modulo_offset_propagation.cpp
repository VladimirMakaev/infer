/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// `%` in C++ is truncated remainder: the result takes the sign of the dividend. Once `v % m` is
// known, `(v + c) % m` is congruent to `v % m + c`, but which representative of that class it is
// depends on the sign of `v + c`: with `v % 3 == 0`, `(v - 1) % 3` is -1 for `v == 0` and 2 for
// `v == 3`. The analyser must only rule out a remainder that no value allows.
//
// Every offset below is smaller than its divisor, so no rewrite of the offset is involved. The
// equality guard makes the analyser hold `sum` as `v` plus the offset.

namespace modulo_offset_propagation {

// `v % 3 == 0` allows v == 3, and then `(v - 1) % 3` is 2.
void zero_remainder_offset_bad(int sum, int v) {
  if (sum != v - 1) {
    return;
  }
  if (v % 3 != 0) {
    return;
  }
  if (sum % 3 == 2) {
    int* p = nullptr;
    *p = 1;
  }
}

// 1 is not congruent to -1 modulo 3, whatever the sign of `v - 1`.
void zero_remainder_offset_other_class_ok(int sum, int v) {
  if (sum != v - 1) {
    return;
  }
  if (v % 3 != 0) {
    return;
  }
  if (sum % 3 == 1) {
    int* p = nullptr;
    *p = 1;
  }
}

// `v % 5 == 1` allows v == 6, and then `(v - 3) % 5` is 3 (v == 1 gives -2).
void positive_remainder_offset_bad(int sum, int v) {
  if (sum != v - 3) {
    return;
  }
  if (v % 5 != 1) {
    return;
  }
  if (sum % 5 == 3) {
    int* p = nullptr;
    *p = 1;
  }
}

// `v % 5 == 4` means v >= 4, so `v - 3` is positive and its remainder can only be 1, never -4.
void positive_remainder_offset_sign_known_ok(int sum, int v) {
  if (sum != v - 3) {
    return;
  }
  if (v % 5 != 4) {
    return;
  }
  if (sum % 5 == -4) {
    int* p = nullptr;
    *p = 1;
  }
}

// TRUE POSITIVE: the same conditions with the remainder that v == 4 does give.
void positive_remainder_offset_sign_known_bad(int sum, int v) {
  if (sum != v - 3) {
    return;
  }
  if (v % 5 != 4) {
    return;
  }
  if (sum % 5 == 1) {
    int* p = nullptr;
    *p = 1;
  }
}

// `v % 5 == -1` allows v == -6, and then `(v + 3) % 5` is -3 (v == -1 gives 2).
void negative_remainder_offset_bad(int sum, int v) {
  if (sum != v + 3) {
    return;
  }
  if (v % 5 != -1) {
    return;
  }
  if (sum % 5 == -3) {
    int* p = nullptr;
    *p = 1;
  }
}

// `v % 5 == -4` means v <= -4, so `v + 3` is negative and its remainder can only be -1, never 4.
void negative_remainder_offset_sign_known_ok(int sum, int v) {
  if (sum != v + 3) {
    return;
  }
  if (v % 5 != -4) {
    return;
  }
  if (sum % 5 == 4) {
    int* p = nullptr;
    *p = 1;
  }
}

// The remainder of the offset sum is learnt first: `(v - 1) % 3 == 2` allows v == 3, and then
// `v % 3` is 0.
void offset_remainder_first_bad(int sum, int v) {
  if (sum != v - 1) {
    return;
  }
  if (sum % 3 != 2) {
    return;
  }
  if (v % 3 == 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// `(v - 1) % 3 == 2` means v >= 3, so `v % 3` is 0 and never 1.
void offset_remainder_first_ok(int sum, int v) {
  if (sum != v - 1) {
    return;
  }
  if (sum % 3 != 2) {
    return;
  }
  if (v % 3 == 1) {
    int* p = nullptr;
    *p = 1;
  }
}

// The same through a callee: its path to `return 1` must survive in its summary.
int minus1(int sum, int v) {
  if (sum == 123456 || sum != v - 1) {
    return 0;
  }
  if (v % 3 != 0) {
    return 0;
  }
  int result = sum % 3;
  if (result != 2) {
    return 0;
  }
  return 1;
}

// `3 % 3` is 0 and `(3 - 1) % 3` is 2, so the dereference is reached.
void propagation_small_offset_bad() {
  if (minus1(2, 3) == 1) {
    int* p = nullptr;
    *p = 1;
  }
}

int minus4(int sum, int v) {
  if (sum == 123456 || sum != v - 4) {
    return 0;
  }
  if (v % 3 != 2) {
    return 0;
  }
  int result = sum % 3;
  if (result != 1) {
    return 0;
  }
  return 1;
}

// TRUE POSITIVE through a callee: `8 % 3` is 2 and `(8 - 4) % 3` is 1.
void propagation_guarded_bad() {
  if (minus4(4, 8) == 1) {
    int* p = nullptr;
    *p = 1;
  }
}

int plus4(int sum, int v) {
  if (sum == 123456 || sum != v + 4) {
    return 0;
  }
  return sum % 3;
}

int plus7(int sum, int v) {
  if (sum == 123456 || sum != v + 7) {
    return 0;
  }
  return sum % 3;
}

// Both sums are in range and differ by 3, so one cannot be divisible by 3 without the other.
void congruent_callees_ok(int v) {
  if (v < -100 || v > 100) {
    return;
  }
  if (plus4(v + 4, v) == 0 && plus7(v + 7, v) != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

} // namespace modulo_offset_propagation
