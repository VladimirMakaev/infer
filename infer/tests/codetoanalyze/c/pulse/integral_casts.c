/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>
#include <stdint.h>

// the operand of a cast is read with its own type, not with the type of the cast

void use_byte(unsigned char b);

void byte_argument_then_negative_bad(int c) {
  use_byte((unsigned char)c);
  if (c < 0) {
    int* p = NULL;
    *p = 42;
  }
}

// values known to be constants are converted to the type of the cast

void known_constant_cast_wraps_bad() {
  uint32_t u = 0xffffffffu;
  int32_t r = (int32_t)u;
  if (r == -1) {
    int* p = NULL;
    *p = 42;
  }
}

// results of calls are in the range of their type

int8_t get_int8(void);

void call_result_in_range_ok() {
  int x = get_int8();
  if (x > 127) {
    int* p = NULL;
    *p = 42;
  }
}

void call_result_negative_bad() {
  int x = get_int8();
  if (x < 0) {
    int* p = NULL;
    *p = 42;
  }
}

// a cast of a value that may be in range is the identity: [r] is [u], which is not negative
// (this was reported only because [u] was read as an [int32_t])
void FN_unsigned_to_signed_negative_bad(uint32_t u) {
  int32_t r = (int32_t)u;
  if (r < 0) {
    int* p = NULL;
    *p = 42;
  }
}

// comparisons of values converted to [unsigned] are unsigned: a negative value fails the check

int unsigned_bounds_check_ok(int i) {
  if ((unsigned)i >= 10u) {
    return 0;
  }
  if (i < 0) {
    int* p = NULL;
    *p = 42;
  }
  return 1;
}

void unsigned_bounds_check_negative_bad(int i) {
  if ((unsigned)i >= 10u) {
    if (i < 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void variable_bound_check_ok(int i, int n) {
  if ((unsigned)i < (unsigned)n) {
    if (i < 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void large_constant_bound_negative_bad(int i) {
  if ((unsigned)i < 0xfffffff0u) {
    if (i < 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void implicit_unsigned_comparison_ok(int i) {
  size_t n = 16;
  if (i < n) {
    if (i < 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// narrower operands are compared as [int]
void byte_comparison_then_negative_bad(int c) {
  if ((unsigned char)c < 10) {
    if (c < 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// a negative [n] converts to a value above any non-negative [i]
void negative_bound_bad(int i, int n) {
  if (i >= 0 && n < 0 && (unsigned)i < (unsigned)n) {
    int* p = NULL;
    *p = 42;
  }
}

// a value known to be outside the range of the type of a cast is converted: by one cycle when its
// type spans one cycle, so the converted value is exact

int get_int_value(void);
unsigned int get_unsigned_value(void);

void negative_to_unsigned_bad() {
  int len = get_int_value();
  if (len < 0) {
    unsigned int u = (unsigned int)len;
    int* p = NULL;
    *p = (int)(u & 1);
  }
}

void minus_one_to_unsigned_max_bad() {
  int len = get_int_value();
  if (len < 0) {
    unsigned int u = (unsigned int)len;
    if (len == -1 && u == 4294967295u) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void minus_one_to_other_unsigned_ok() {
  int len = get_int_value();
  if (len < 0) {
    unsigned int u = (unsigned int)len;
    if (len == -1 && u != 4294967295u) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void large_unsigned_to_negative_bad() {
  unsigned int u = get_unsigned_value();
  if (u > 2147483648u) {
    int s = (int)u;
    if (s < 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void large_unsigned_to_positive_ok() {
  unsigned int u = get_unsigned_value();
  if (u > 2147483648u) {
    int s = (int)u;
    if (s >= 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// a value that may be in range keeps its value, and its relations
void unknown_sign_to_size_ok() {
  int len = get_int_value();
  size_t n = (size_t)len;
  if (len == 0 && n != 0) {
    int* p = NULL;
    *p = 42;
  }
}

void nonnegative_to_size_ok() {
  int len = get_int_value();
  if (len < 0) {
    return;
  }
  size_t n = (size_t)len;
  if (n != (size_t)len || (len == 0 && n != 0)) {
    int* p = NULL;
    *p = 42;
  }
}

// a converted value has the type of the cast, so a further cast converts it back exactly

void nested_round_trip_from_negative_bad() {
  int x = get_int_value();
  if (x < 0) {
    int y = (int)(unsigned int)x;
    if (y == x) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void nested_round_trip_from_large_bad() {
  unsigned int u = get_unsigned_value();
  if (u > 2147483647u) {
    unsigned int v = (unsigned int)(int)u;
    if (v == u) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void stored_round_trip_from_negative_bad() {
  int x = get_int_value();
  if (x < 0) {
    unsigned int u = (unsigned int)x;
    int y = (int)u;
    if (y == x) {
      int* p = NULL;
      *p = 42;
    }
  }
}

__int128 get_int128_value(void);

void nested_round_trip_128_bad() {
  __int128 x = get_int128_value();
  if (x < 0) {
    __int128 y = (__int128)(unsigned __int128)x;
    if (y == x) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// a narrowing of a value known to be out of range does not constrain the value
long get_long_value(void);

void narrowing_copy_after_large_bad() {
  long l = get_long_value();
  if (l > 200) {
    char c = (char)l;
    int* p = NULL;
    *p = 42;
  }
}

// two conversions of one value to one type agree, even when the value wraps more than once
void same_value_converted_twice_ok() {
  int x = get_int_value();
  if (x > 255) {
    if ((unsigned char)x != (unsigned char)x) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// a converted value keeps the taint of its operand

int int_source(void);
void sink_int(int);

void tainted_negative_to_unsigned_bad() {
  int x = int_source();
  if (x < 0) {
    unsigned int u = (unsigned int)x;
    sink_int((int)u);
  }
}

void tainted_large_to_byte_bad() {
  int x = int_source();
  if (x > 255) {
    sink_int((unsigned char)x);
  }
}
