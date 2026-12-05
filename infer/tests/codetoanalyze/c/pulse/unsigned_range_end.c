/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>

// A value at an end of its type's range is that end: an unsigned n with n <= 0
// is 0, and a later n != 0 cannot hold.

unsigned get_unsigned(void);
size_t get_size(void);
unsigned char get_byte(void);
int get_int(void);

void unsigned_at_most_zero_then_nonzero_ok(void) {
  unsigned n = get_unsigned();
  if (n <= 0) {
    if (n != 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void size_not_positive_then_nonzero_ok(void) {
  size_t n = get_size();
  if (!(0 < n)) {
    if (n != 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// the upper end: an unsigned char that is at least 255 is 255
void byte_at_least_max_then_other_ok(void) {
  unsigned char b = get_byte();
  if (b >= 255) {
    if (b != 255) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// controls: 0 itself is reachable, and a signed value can be negative
void unsigned_zero_bad(void) {
  unsigned n = get_unsigned();
  if (n <= 0) {
    int* p = NULL;
    *p = 42;
  }
}

void signed_at_most_zero_then_nonzero_bad(void) {
  int n = get_int();
  if (n <= 0) {
    if (n != 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void byte_below_max_bad(void) {
  unsigned char b = get_byte();
  if (b >= 254) {
    if (b != 255) {
      int* p = NULL;
      *p = 42;
    }
  }
}
