/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdint.h>

// A member that occupies no storage, such as a flexible or zero-length array or an empty struct,
// can start where the object ends, so its address can be the address of a field of the next local.
// Applying a summary that needs the two addresses equal is not refused.

struct Header {
  int tag;
  unsigned char tail[];
};

struct ZeroTail {
  int tag;
  unsigned char tail[0];
};

struct Empty {};

struct WithEmpty {
  int tag;
  struct Empty end;
};

struct Trailer {
  int field;
};

static int same_address(uintptr_t p, uintptr_t q) { return p == q; }

int flexible_tail_address_alias_bad(void) {
  struct Trailer b = {0};
  struct Header a = {0};
  if (same_address((uintptr_t)&a.tail, (uintptr_t)&b.field)) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int zero_length_tail_address_alias_bad(void) {
  struct Trailer b = {0};
  struct ZeroTail a = {0};
  if (same_address((uintptr_t)&a.tail, (uintptr_t)&b.field)) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int empty_member_address_alias_bad(void) {
  struct Trailer b = {0};
  struct WithEmpty a = {0};
  if (same_address((uintptr_t)&a.end, (uintptr_t)&b.field)) {
    int* p = 0;
    return *p;
  }
  return 0;
}
