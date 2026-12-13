/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <limits.h>

// An ignored constant (here -1) used as an initializer that every path
// overwrites is a sentinel, also when the target is unsigned and the value
// stored is the converted constant, e.g. 0xFFFFFFFF.

enum node_kind { NODE_INPUT, NODE_FILTER, NODE_OUTPUT, NODE_SENTINEL };

int use_kind(enum node_kind kind);
int next_int(void);
unsigned next_unsigned(void);

int enum_sentinel_ok(int filter) {
  enum node_kind kind = -1;
  if (filter) {
    kind = NODE_FILTER;
  } else {
    kind = NODE_OUTPUT;
  }
  return use_kind(kind);
}

unsigned unsigned_sentinel_ok(void) {
  unsigned value = -1;
  value = next_unsigned();
  return value;
}

unsigned char unsigned_char_sentinel_ok(void) {
  unsigned char value = -1;
  value = next_unsigned();
  return value;
}

int int_sentinel_ok(void) {
  int value = -1;
  value = next_int();
  return value;
}

// The analysis sees the value stored, not how it was written: an all-bits-set
// constant is the same value as -1 converted to the target type, so it is
// ignored too, as `int mask = 0xffffffff;` already is for a signed target.

int signed_all_bits_ok(void) {
  int mask = 0xffffffff;
  mask = next_int();
  return mask;
}

unsigned all_bits_literal_ok(void) {
  unsigned mask = 0xffffffffU;
  mask = next_unsigned();
  return mask;
}

// UINT_MAX expands to (__INT_MAX__ * 2U + 1U): the frontend does not fold
// that arithmetic, so the stored value is not seen as a constant
unsigned FP_uint_max_ok(void) {
  unsigned mask = UINT_MAX;
  mask = next_unsigned();
  return mask;
}

unsigned char unsigned_char_all_bits_ok(void) {
  unsigned char mask = 0xFF;
  mask = next_unsigned();
  return mask;
}

unsigned char overwritten_assignment_ok(unsigned char mask, int enable_all) {
  if (enable_all) {
    mask = 255;
    mask = 15;
  }
  return mask;
}

// ~0u converted to unsigned char is folded by the frontend to 255, the same
// stored value as -1 converted
unsigned char narrowed_complement_ok(void) {
  unsigned char mask = ~0u;
  mask = next_unsigned();
  return mask;
}

// at full width there is no conversion to fold: the complement stays in SIL
// and is not evaluated, as for UINT_MAX
unsigned FP_full_width_complement_ok(void) {
  unsigned mask = ~0u;
  mask = next_unsigned();
  return mask;
}

// (_Bool)-1 is 1, which is not ignored here, but the frontend keeps the
// conversion to _Bool as the identity and stores 4294967295, the converted -1
unsigned FN_bool_minus_one_bad(void) {
  unsigned value = (_Bool)-1;
  value = next_unsigned();
  return value;
}

int enum_non_sentinel_bad(int filter) {
  enum node_kind kind = NODE_OUTPUT;
  if (filter) {
    kind = NODE_FILTER;
  } else {
    kind = NODE_INPUT;
  }
  return use_kind(kind);
}

unsigned unsigned_non_sentinel_bad(void) {
  unsigned value = -2;
  value = next_unsigned();
  return value;
}
