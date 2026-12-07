/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdlib.h>

// a sizeof is a size_t constant: converted to a narrower type, it wraps

void sizeof_to_signed_char_ok() {
  signed char c = sizeof(char[300]);
  if (c != 44) {
    int* p = NULL;
    *p = 42;
  }
}

void sizeof_to_signed_char_bad() {
  signed char c = sizeof(char[300]);
  if (c == 44) {
    int* p = NULL;
    *p = 42;
  }
}

void sizeof_fits_int_ok() {
  int n = sizeof(char[300]);
  if (n != 300) {
    int* p = NULL;
    *p = 42;
  }
}

void sizeof_fits_int_bad() {
  int n = sizeof(char[300]);
  if (n == 300) {
    int* p = NULL;
    *p = 42;
  }
}
