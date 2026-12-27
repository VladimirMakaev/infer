/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "weak_definitions.h"

// Only the linkage of a non-member function defined without inline, constexpr, static or
// template arguments is known; the linkage of other definitions depends on more than their
// declaration. A known one is kept over an unknown one, and between two unknown ones the choice
// is as before.

void strong_over_weak_free_function_bad() {
  if (weak_zero_strong_one() == 1) {
    int* p = nullptr;
    *p = 1;
  }
}

void strong_over_inline_bad() {
  if (inline_zero_strong_one() == 1) {
    int* p = nullptr;
    *p = 1;
  }
}

// FN: the definitions of a method are not ranked, and the weak one is kept here
void FN_strong_over_weak_method_bad() {
  WeakOrStrong x;
  if (x.method_weak_zero_strong_one() == 1) {
    int* p = nullptr;
    *p = 1;
  }
}

// FN: the definitions of a template specialization are not ranked, and the weak one is kept here
void FN_strong_over_weak_specialization_bad() {
  if (specialized_weak_zero_strong_one<int>() == 1) {
    int* p = nullptr;
    *p = 1;
  }
}
