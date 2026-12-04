/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>
#include <stdint.h>

// A value read, written or returned with an integer type gets a fact that it is in the range of
// that type. A value keeps the fact of the first type it was seen with: casts of non-constant
// values are the identity, so a later type can be a narrowing that does not hold.

long get_long(void);
int get_int(void);
size_t get_size(void);
unsigned char* get_bytes(void);
unsigned char get_uchar(void);

void narrowing_copy_then_large_bad() {
  long l = get_long();
  char c = (char)l;
  if (l > 200) {
    int* p = NULL;
    *p = 42;
  }
}

void unsigned_copy_then_negative_bad() {
  int s = get_int();
  unsigned int u = s;
  if (s < 0) {
    int* p = NULL;
    *p = 42;
  }
}

void unsigned_copy_read_back_then_negative_bad() {
  int s = get_int();
  unsigned int u = s;
  unsigned int v = u;
  if (s < 0) {
    int* p = NULL;
    *p = 42;
  }
}

// a widening keeps the range of the narrower type the value was read with

void widening_copy_then_out_of_range_ok() {
  int x = *get_bytes();
  if (x > 255) {
    int* p = NULL;
    *p = 42;
  }
}

void widening_copy_then_in_range_bad() {
  int x = *get_bytes();
  if (x == 255) {
    int* p = NULL;
    *p = 42;
  }
}

void same_type_copy_then_out_of_range_ok() {
  int x = get_int();
  int y = x;
  if (y > 2147483647) {
    int* p = NULL;
    *p = 42;
  }
}

void same_type_copy_then_in_range_bad() {
  int x = get_int();
  int y = x;
  if (y > 1000) {
    int* p = NULL;
    *p = 42;
  }
}

// a cast of a value known to be out of range does not keep the value
void narrowing_copy_after_large_bad() {
  long l = get_long();
  if (l > 200) {
    char c = (char)l;
    int* p = NULL;
    *p = 42;
  }
}

// When two values with facts of different types are made equal, the value read first represents
// both and keeps its fact; the fact of the other value is dropped.

void equal_to_byte_then_out_of_range_ok() {
  unsigned char c = get_uchar();
  int i = get_int();
  if (c == i) {
    if (i > 255) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// [c == i] makes [i] at most 255, but the range of [int] is kept here
void FP_equal_to_byte_read_last_then_out_of_range_ok() {
  int i = get_int();
  unsigned char c = get_uchar();
  if (i == c) {
    if (i > 255) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void unsigned_equal_then_negative_bad() {
  int len = get_int();
  size_t n = get_size();
  if ((size_t)len == n) {
    if (len < 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// [len == -1] and [n == SIZE_MAX] reach the dereference, but the range of [size_t] is kept here:
// the sign of [len] is unknown at the cast, which keeps its value
void FN_unsigned_equal_read_first_then_negative_bad() {
  size_t n = get_size();
  int len = get_int();
  if (n == (size_t)len) {
    if (len < 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}
