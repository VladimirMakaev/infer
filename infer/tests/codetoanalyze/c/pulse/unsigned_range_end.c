/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>

// Limitation: an unsigned value at most 0 is 0 (and an unsigned char at least
// 255 is 255), so a later n != 0 cannot hold. The value's type range is only
// used to refute a bound lying wholly outside it (n < 0, b > 255), not
// combined with a bound at its edge, so the path is not ruled out.

unsigned get_unsigned(void);
size_t get_size(void);
unsigned char get_byte(void);
int get_int(void);

// FP: n <= 0 on an unsigned does not make n == 0, so n != 0 stays feasible
void FP_unsigned_at_most_zero_then_nonzero_ok(void) {
  unsigned n = get_unsigned();
  if (n <= 0) {
    if (n != 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// FP: !(0 < n) on a size_t does not make n == 0, so n != 0 stays feasible
void FP_size_not_positive_then_nonzero_ok(void) {
  size_t n = get_size();
  if (!(0 < n)) {
    if (n != 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// FP: at the upper end, b >= 255 on an unsigned char does not make b == 255
void FP_byte_at_least_max_then_other_ok(void) {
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

// a bound above the lower end leaves a nonzero value: n == 1
void unsigned_at_most_one_then_nonzero_bad(void) {
  unsigned n = get_unsigned();
  if (n <= 1) {
    if (n != 0) {
      int* p = NULL;
      *p = 42;
    }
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
