/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

int gnu89_inline_one_weak_zero(void);
int gnu89_extern_inline_zero_weak_one(void);
int strong_one_weak_zero(void);

// the linker uses the GNU89 inline definition, a strong symbol
void gnu89_inline_over_weak_bad(void) {
  if (gnu89_inline_one_weak_zero() == 1) {
    int* p = 0;
    *p = 1;
  }
}

// a GNU89 extern inline definition emits no symbol: the linker uses the weak definition
void weak_over_gnu89_extern_inline_bad(void) {
  if (gnu89_extern_inline_zero_weak_one() == 1) {
    int* p = 0;
    *p = 1;
  }
}

void strong_over_weak_bad(void) {
  if (strong_one_weak_zero() == 1) {
    int* p = 0;
    *p = 1;
  }
}
