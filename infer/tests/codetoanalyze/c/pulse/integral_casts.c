/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>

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

// casts of non-constant values are the identity: [r] is [u], which is not negative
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

// a value whose bounds place it in a single period of the target type is converted exactly

int get_int(void);
unsigned get_unsigned(void);
unsigned char get_byte(void);

void negative_to_unsigned_wraps_bad() {
  int x = get_int();
  if (x == -1) {
    unsigned u = (unsigned)x;
    if (u == 0xffffffffu) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void negative_to_unsigned_wraps_ok() {
  int x = get_int();
  if (x == -1) {
    unsigned u = (unsigned)x;
    if (u != 0xffffffffu) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void narrowed_large_value_then_read_bad() {
  int n = get_int();
  if (n < 1000 || n >= 1024) {
    return;
  }
  unsigned char low = (unsigned char)n;
  int copy = low;
  int* p = NULL;
  *p = copy;
}

// a value that may lie in several periods is not converted: [low] keeps the value of [n], which is
// not in the range of the type [low] is read with, so the path is wrongly cut
void FN_narrowed_value_of_several_periods_then_read_bad() {
  int n = get_int();
  if (n < 1000) {
    return;
  }
  unsigned char low = (unsigned char)n;
  int copy = low;
  int* p = NULL;
  *p = copy;
}

void narrowed_large_value_in_range_ok() {
  int n = get_int();
  if (n < 1000) {
    return;
  }
  unsigned char low = (unsigned char)n;
  if (low > 255) {
    int* p = NULL;
    *p = 42;
  }
}

void narrowed_value_known_period_bad() {
  int n = get_int();
  if (n >= 256 && n < 512) {
    unsigned char low = (unsigned char)n;
    if (low == n - 256) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void narrowed_value_known_period_ok() {
  int n = get_int();
  if (n >= 256 && n < 512) {
    unsigned char low = (unsigned char)n;
    if (low != n - 256) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void narrowed_twice_in_known_period_ok() {
  int n = get_int();
  if (n >= 256 && n < 512) {
    unsigned char first = (unsigned char)n;
    unsigned char second = (unsigned char)n;
    if (first != second) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void distant_period_comparison_bad() {
  int n = get_int();
  if (n >= 512 && n < 514 && (unsigned char)n == 1) {
    int* p = NULL;
    *p = 42;
  }
}

void distant_period_comparison_ok() {
  int n = get_int();
  if (n >= 512 && n < 514 && (unsigned char)n == 2) {
    int* p = NULL;
    *p = 42;
  }
}

void negative_distant_period_comparison_ok() {
  int n = get_int();
  if (n >= -512 && n < -510 && (unsigned char)n == 2) {
    int* p = NULL;
    *p = 42;
  }
}

void short_distant_period_comparison_ok() {
  int n = get_int();
  if (n >= 131072 && n < 131074 && (unsigned short)n == 2) {
    int* p = NULL;
    *p = 42;
  }
}

unsigned long long get_unsigned_long_long(void);

void unsigned_distant_period_comparison_ok() {
  unsigned long long n = get_unsigned_long_long();
  if (n >= 8589934592ull && n < 8589934594ull && (unsigned)n == 2) {
    int* p = NULL;
    *p = 42;
  }
}

static unsigned char low_byte_of_second_block(int n) {
  if (n < 256 || n >= 512) {
    return 0;
  }
  return (unsigned char)n;
}

void converted_in_callee_bad() {
  int n = get_int();
  if (n >= 256 && n < 512 && low_byte_of_second_block(n) == n - 256) {
    int* p = NULL;
    *p = 42;
  }
}

void converted_in_callee_ok() {
  int n = get_int();
  if (n >= 256 && n < 512 && low_byte_of_second_block(n) != n - 256) {
    int* p = NULL;
    *p = 42;
  }
}

// comparisons that no converted value satisfies do not use up the disjuncts of the analysis: the
// caller of [select_by_low_byte] still dereferences the null pointer it returns for 512 and 513

static int table[32];

static int* select_by_low_byte(int n) {
  if (n < 512 || n > 513) {
    return table;
  }
  int* p = NULL;
  if ((unsigned char)n == 2) p = table + 2;
  if ((unsigned char)n == 3) p = table + 3;
  if ((unsigned char)n == 4) p = table + 4;
  if ((unsigned char)n == 5) p = table + 5;
  if ((unsigned char)n == 6) p = table + 6;
  if ((unsigned char)n == 7) p = table + 7;
  if ((unsigned char)n == 8) p = table + 8;
  if ((unsigned char)n == 9) p = table + 9;
  if ((unsigned char)n == 10) p = table + 10;
  if ((unsigned char)n == 11) p = table + 11;
  if ((unsigned char)n == 12) p = table + 12;
  if ((unsigned char)n == 13) p = table + 13;
  if ((unsigned char)n == 14) p = table + 14;
  if ((unsigned char)n == 15) p = table + 15;
  if ((unsigned char)n == 16) p = table + 16;
  if ((unsigned char)n == 17) p = table + 17;
  if ((unsigned char)n == 18) p = table + 18;
  if ((unsigned char)n == 19) p = table + 19;
  if ((unsigned char)n == 20) p = table + 20;
  if ((unsigned char)n == 21) p = table + 21;
  return p;
}

void select_by_low_byte_null_bad() { *select_by_low_byte(get_int()) = 1; }

// a value that may lie in several periods is not converted: comparisons are about the value
// itself, which is right when no converted value satisfies them either

void across_period_boundary_comparison_ok() {
  int n = get_int();
  if (n >= 511 && n < 513 && (unsigned char)n == 1) {
    int* p = NULL;
    *p = 42;
  }
}

void congruence_guard_comparison_ok() {
  int n = get_int();
  if (n >= 1000 && n % 256 == 1 && (unsigned char)n == 2) {
    int* p = NULL;
    *p = 42;
  }
}

// ...and wrong when a converted value does: 512 converts to 0
void FN_across_period_boundary_comparison_bad() {
  int n = get_int();
  if (n >= 511 && n < 513 && (unsigned char)n == 0) {
    int* p = NULL;
    *p = 42;
  }
}

// a value known to lie in one period of a signed type converts exactly too

void high_unsigned_to_signed_odd_remainder_bad() {
  unsigned x = get_unsigned();
  if (x >= 0x80000000u && (x & 1u) == 1u && (int)x % 2 == -1) {
    int* p = NULL;
    *p = 42;
  }
}

void high_unsigned_to_signed_is_negative_ok() {
  unsigned x = get_unsigned();
  if (x >= 0x80000000u && (int)x >= 0) {
    int* p = NULL;
    *p = 42;
  }
}

void high_unsigned_64_to_signed_remainder_bad() {
  unsigned long long x = get_unsigned_long_long();
  if (x >= 0x8000000000000000ull && (x & 7ull) == 7ull && (long long)x % 8 == -1) {
    int* p = NULL;
    *p = 42;
  }
}

void narrowed_twice_ok() {
  int n = get_int();
  unsigned char first = (unsigned char)n;
  unsigned char second = (unsigned char)n;
  if (first != second) {
    int* p = NULL;
    *p = 42;
  }
}

void negative_status_converted_on_error_path_bad() {
  int ret = get_int();
  if (ret < 0) {
    unsigned code = (unsigned)ret;
    use_byte((unsigned char)code);
    int* p = NULL;
    *p = 42;
  }
}

static void keep_byte(unsigned char b) { use_byte(b); }

void large_value_passed_as_byte_bad() {
  int c = get_int();
  if (c >= 1000 && c < 1024) {
    keep_byte((unsigned char)c);
    int* p = NULL;
    *p = 42;
  }
}

void in_range_value_is_unchanged_ok() {
  unsigned char c = get_byte();
  unsigned u = c;
  if (u != c) {
    int* p = NULL;
    *p = 42;
  }
}

// a round trip of an address through integers as wide as a pointer keeps the address
void pointer_round_trip_through_signed_use_after_free_bad() {
  int* a = (int*)malloc(sizeof(int));
  if (a == NULL) {
    return;
  }
  intptr_t ip = (intptr_t)a;
  int* alias = (int*)(uintptr_t)ip;
  free(a);
  *alias = 1;
}

int* stack_address_round_trip_bad() {
  int local = 0;
  return (int*)(uintptr_t)(intptr_t)&local;
}

static int* round_trip(int* p) { return (int*)(uintptr_t)(intptr_t)p; }

void round_trip_in_callee_use_after_free_bad() {
  int* a = (int*)malloc(sizeof(int));
  if (a == NULL) {
    return;
  }
  int* saved = round_trip(a);
  free(a);
  *saved = 1;
}

// a known value of an enumeration is converted like any other

enum PacketKind { PACKET_SMALL = 0, PACKET_LARGE = 256 };

enum PacketKind get_packet_kind(void);

void large_enumerator_to_byte_bad() {
  enum PacketKind kind = get_packet_kind();
  if (kind == PACKET_LARGE) {
    unsigned char code = (unsigned char)kind;
    if (code == 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void large_enumerator_to_byte_ok() {
  enum PacketKind kind = get_packet_kind();
  if (kind == PACKET_LARGE) {
    unsigned char code = (unsigned char)kind;
    if (code != 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// a value that may already be in the range is kept as it is, so a bound learned on it afterwards
// applies to the converted value too, also through a callee
void bound_learned_after_conversion_ok() {
  int i = get_int();
  unsigned u = (unsigned)i;
  if (i >= 0 && i < 10 && u >= 10) {
    int* p = NULL;
    *p = 42;
  }
}

static unsigned to_unsigned(int i) { return (unsigned)i; }

void bound_learned_after_conversion_in_callee_ok() {
  int i = get_int();
  unsigned u = to_unsigned(i);
  if (i >= 0 && i < 10 && u >= 10) {
    int* p = NULL;
    *p = 42;
  }
}

void bound_learned_after_conversion_bad() {
  int i = get_int();
  unsigned u = (unsigned)i;
  if (i >= 0 && i < 10 && u < 10) {
    int* p = NULL;
    *p = 42;
  }
}

// bit-fields are stored without narrowing
struct nibble {
  unsigned value : 4;
};

void FN_bitfield_store_wraps_bad() {
  struct nibble n;
  n.value = 17;
  if (n.value == 1) {
    int* p = NULL;
    *p = 42;
  }
}
