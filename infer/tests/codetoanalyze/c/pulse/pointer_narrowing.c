/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdint.h>

// a pointer converted to an integer type narrower than a pointer keeps its low bits, but the
// frontend keeps the whole pointer, constant or not: folding a constant one waits for Pulse to
// compare a converted value equal to half the unsigned range (see pointer_half_* below)

void FN_pointer_narrowing_low_byte_bad(void) {
  unsigned char low = (unsigned char)(void*)0x1234;
  if (low == 0x34) {
    int* p = 0;
    *p = 1;
  }
}

void FP_pointer_narrowing_low_byte_ok(void) {
  unsigned char low = (unsigned char)(void*)0x1234;
  if (low == 0x1234) {
    int* p = 0;
    *p = 1;
  }
}

// the low 32 bits of (void*)-2L are 0xfffffffe, below the bound; those of (void*)-1L are
// 0xffffffff, not above it

void narrowed_pointer_below_local_limit_bad(void) {
  void* p = (void*)-2L;
  unsigned int limit = 0xffffffffu;
  if ((unsigned int)p < limit) {
    int* q = 0;
    *q = 1;
  }
}

void narrowed_pointer_above_local_limit_ok(void) {
  void* p = (void*)-1L;
  unsigned int limit = 0xffffffffu;
  if ((unsigned int)p > limit) {
    int* q = 0;
    *q = 1;
  }
}

// the low 32 bits of (void*)0x180000000UL are 0x80000000, half the unsigned range, which is also
// what INT_MIN converts to

void pointer_half_le_bad(void) {
  int x = -2147483647 - 1;
  if ((unsigned int)x <= (unsigned int)(void*)0x180000000UL) {
    int* p = 0;
    *p = 1;
  }
}

void pointer_half_gt_ok(void) {
  int x = -2147483647 - 1;
  if ((unsigned int)x > (unsigned int)(void*)0x180000000UL) {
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

// a null pointer converted to an integer as wide as a pointer and back is still null

void null_round_trip_through_uintptr_bad(void) {
  int* p = 0;
  int* q = (int*)(uintptr_t)p;
  *q = 1;
}
