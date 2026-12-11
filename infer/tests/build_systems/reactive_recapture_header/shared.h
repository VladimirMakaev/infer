/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

void variant_one();
void variant_two();
void variant_three();

/* Defined by every file that includes it, in the version VARIANT; version 3 has eight more local
   variables, so its stored attributes sort last, then version 2's, then version 1's. Versions 2
   and 3 dereference null on the same line. */
inline int duplicate() {
#if VARIANT == 3
  int l1 = 1, l2 = 2, l3 = 3, l4 = 4, l5 = 5, l6 = 6, l7 = 7, l8 = 8;
  variant_three();
#elif VARIANT == 2
  variant_two();
#endif
#if VARIANT >= 2
  int* p = nullptr;
  return *p;
#else
  variant_one();
  return 0;
#endif
}
