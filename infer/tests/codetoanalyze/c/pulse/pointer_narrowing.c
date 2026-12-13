/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// a pointer converted to an integer type narrower than a pointer keeps its low bits

void pointer_narrowing_low_byte_bad(void) {
  unsigned char low = (unsigned char)(void*)0x1234;
  if (low == 0x34) {
    int* p = 0;
    *p = 1;
  }
}

void pointer_narrowing_low_byte_ok(void) {
  unsigned char low = (unsigned char)(void*)0x1234;
  if (low == 0x1234) {
    int* p = 0;
    *p = 1;
  }
}

// a conversion to an integer as wide as a pointer keeps the value

void pointer_as_wide_integer_bad(void) {
  unsigned long address = (unsigned long)(void*)0x1234;
  if (address == 0x1234) {
    int* p = 0;
    *p = 1;
  }
}
