/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <limits.h>
#include <stddef.h>
#include <stdint.h>

// unsigned arithmetic on known values wraps around

void unsigned_add_wraps_ok() {
  unsigned v = UINT_MAX - 15;
  v += 20;
  if (v != 4) {
    int* p = NULL;
    *p = 42;
  }
}

void unsigned_add_wraps_bad() {
  unsigned v = UINT_MAX - 15;
  v += 20;
  if (v == 4) {
    int* p = NULL;
    *p = 42;
  }
}

void unsigned_sub_wraps_ok() {
  unsigned v = 3;
  v -= 5;
  if (v != UINT_MAX - 1) {
    int* p = NULL;
    *p = 42;
  }
}

void unsigned_sub_wraps_bad() {
  unsigned v = 3;
  v -= 5;
  if (v == UINT_MAX - 1) {
    int* p = NULL;
    *p = 42;
  }
}

void unsigned_mul_wraps_ok() {
  unsigned v = 0x80000000u;
  v *= 2;
  if (v != 0) {
    int* p = NULL;
    *p = 42;
  }
}

void unsigned_mul_wraps_bad() {
  unsigned v = 0x80000000u;
  v *= 2;
  if (v == 0) {
    int* p = NULL;
    *p = 42;
  }
}

void unsigned_binary_add_wraps_ok() {
  unsigned a = UINT_MAX;
  unsigned b = a + 2;
  if (b != 1) {
    int* p = NULL;
    *p = 42;
  }
}

void unsigned_long_long_sub_wraps_bad() {
  unsigned long long v = 0;
  v -= 1;
  if (v == ULLONG_MAX) {
    int* p = NULL;
    *p = 42;
  }
}

// compound assignments and increments of narrower unsigned values convert the result back

void uint8_compound_add_wraps_ok() {
  uint8_t v = 240;
  v += 20;
  if (v != 4) {
    int* p = NULL;
    *p = 42;
  }
}

void uint8_compound_add_wraps_bad() {
  uint8_t v = 240;
  v += 20;
  if (v == 4) {
    int* p = NULL;
    *p = 42;
  }
}

void uint8_increment_wraps_bad() {
  uint8_t v = 255;
  v++;
  if (v == 0) {
    int* p = NULL;
    *p = 42;
  }
}

void ushort_decrement_wraps_ok() {
  unsigned short v = 0;
  --v;
  if (v != USHRT_MAX) {
    int* p = NULL;
    *p = 42;
  }
}

// in C, the value of [++v] is the arithmetic itself

void uint8_increment_condition_wraps_ok() {
  uint8_t v = 255;
  if (++v) {
    int* p = NULL;
    *p = 42;
  }
}

void uint8_increment_condition_wraps_bad() {
  uint8_t v = 255;
  if (!++v) {
    int* p = NULL;
    *p = 42;
  }
}

// counters that wrap within the loop iterations explored

void tick(void);

void unsigned_wrap_cannot_exit_ok() {
  for (unsigned i = UINT_MAX - 1; i <= UINT_MAX; ++i) {
    tick();
  }
  int* p = NULL;
  *p = 42;
}

void unsigned_wrap_pure_ok() {
  unsigned value = UINT_MAX - 1;
  for (int i = 0; i < 2; ++i) {
    ++value;
  }
  if (value != 0) {
    int* p = NULL;
    *p = 42;
  }
}

void unsigned_wrap_pure_bad() {
  unsigned value = UINT_MAX - 1;
  for (int i = 0; i < 2; ++i) {
    ++value;
  }
  if (value == 0) {
    int* p = NULL;
    *p = 42;
  }
}

void narrower_wrap_pure_ok() {
  uint8_t value = 254;
  for (int i = 0; i < 2; ++i) {
    ++value;
  }
  if (value != 0) {
    int* p = NULL;
    *p = 42;
  }
}

void wrapped_value_ok() {
  uint8_t v = 254;
  for (int i = 0; i < 2; ++i) {
    ++v;
    tick();
  }
  if (v != 0) {
    int* p = NULL;
    *p = 42;
  }
}

void unsigned_value_ok() {
  unsigned v = UINT_MAX - 1;
  for (int i = 0; i < 2; ++i) {
    ++v;
    tick();
  }
  if (v != 0) {
    int* p = NULL;
    *p = 42;
  }
}

// no wrap: in-range unsigned results, and narrower operands promoted to [int] (signed results
// stay exact, their overflow is undefined)

void unsigned_add_no_wrap_bad() {
  unsigned v = 10;
  v += 20;
  if (v == 30) {
    int* p = NULL;
    *p = 42;
  }
}

void uint8_promoted_add_no_wrap_bad() {
  uint8_t a = 200;
  int s = a + 100;
  if (s == 300) {
    int* p = NULL;
    *p = 42;
  }
}

void short_promoted_add_no_wrap_bad() {
  short a = SHRT_MAX;
  int s = a + 1;
  if (s == SHRT_MAX + 1) {
    int* p = NULL;
    *p = 42;
  }
}

// converting a result to a narrower signed type is implementation-defined and such results stay
// exact, but on two's complement targets [c] is -128
void FN_signed_char_compound_wraps_bad() {
  signed char c = SCHAR_MAX;
  c += 1;
  if (c < 0) {
    int* p = NULL;
    *p = 42;
  }
}

// only known values wrap: the sum of a value that may be large is not split into its wrapped and
// unwrapped cases, and the unwrapped case is out of range

unsigned get_unsigned(void);

void FN_symbolic_unsigned_wrap_bad() {
  unsigned x = get_unsigned();
  if (x >= UINT_MAX - 5) {
    unsigned y = x + 10;
    if (y < 10) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void FN_symbolic_uint8_wrap_bad() {
  uint8_t x = (uint8_t)get_unsigned();
  if (x >= 250) {
    uint8_t y = x + 10;
    if (y < 10) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// no wrap of a value Pulse leaves unreduced where C reduces or converts it: it can be off by a
// multiple of a narrower width or by a rounding, and wrapping it would decide the branch on a value
// C never computes; C takes the branch in each _bad case

// the arithmetic is in floating point: [x] is 0
void floating_compound_assignment_bad() {
  uint64_t x = 9007199254740995ULL;
  x -= 9007199254740996.0;
  if (x < 1) {
    int* p = NULL;
    *p = 42;
  }
}

void floating_compound_assignment_ok() {
  uint64_t x = 9007199254740995ULL;
  x -= 9007199254740996.0;
  if (x == UINT64_MAX) {
    int* p = NULL;
    *p = 42;
  }
}

// [-x] is UINT_MAX, but Pulse computes -1
void widened_unsigned_negation_bad() {
  unsigned x = 1;
  if ((uint64_t)-x + 1ULL) {
    int* p = NULL;
    *p = 42;
  }
}

void widened_unsigned_negation_ok() {
  unsigned x = 1;
  if (!((uint64_t)-x + 1ULL)) {
    int* p = NULL;
    *p = 42;
  }
}

void widened_unsigned_negation_compare_bad() {
  unsigned x = 1;
  if (((uint64_t)-x + 1ULL) != 0) {
    int* p = NULL;
    *p = 42;
  }
}

void widened_unsigned_negation_compare_ok() {
  unsigned x = 1;
  if (((uint64_t)-x + 1ULL) == 0) {
    int* p = NULL;
    *p = 42;
  }
}

// the summary of [wraparound_add_one] says it returns [x + 1], which is 2^32 here instead of 0
unsigned wraparound_add_one(unsigned x) { return x + 1U; }

void widened_summary_bad() {
  uint64_t x = wraparound_add_one(UINT32_MAX);
  if (x + 18446744069414584320ULL) {
    int* p = NULL;
    *p = 42;
  }
}

void widened_summary_ok() {
  uint64_t x = wraparound_add_one(UINT32_MAX);
  if (!(x + 18446744069414584320ULL)) {
    int* p = NULL;
    *p = 42;
  }
}

// the literal is the same Pulse value as the result of the call
void widened_summary_same_constant_bad() {
  uint64_t k = 4294967296ULL;
  uint64_t x = wraparound_add_one(UINT32_MAX);
  if (x + 18446744069414584320ULL && k != 0) {
    int* p = NULL;
    *p = 42;
  }
}

void widened_summary_same_constant_ok() {
  uint64_t k = 4294967296ULL;
  uint64_t x = wraparound_add_one(UINT32_MAX);
  if (!(x + 18446744069414584320ULL) && k != 0) {
    int* p = NULL;
    *p = 42;
  }
}

// [y] is 0 once [x] is known to be UINT32_MAX
void pruned_widened_bad() {
  unsigned x = get_unsigned();
  uint64_t y = x + 1U;
  if (x == UINT32_MAX) {
    if (y + 18446744069414584320ULL) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void pruned_widened_ok() {
  unsigned x = get_unsigned();
  uint64_t y = x + 1U;
  if (x == UINT32_MAX) {
    if (!(y + 18446744069414584320ULL)) {
      int* p = NULL;
      *p = 42;
    }
  }
}

uint8_t get_byte(void);

// [u] is 0 once [x] is known to be 255
void pruned_byte_cast_bad() {
  uint8_t x = get_byte();
  unsigned u = (uint8_t)(x + 1);
  if (x == 255) {
    if (u + (UINT32_MAX - 255U)) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void pruned_byte_cast_ok() {
  uint8_t x = get_byte();
  unsigned u = (uint8_t)(x + 1);
  if (x == 255) {
    if (!(u + (UINT32_MAX - 255U))) {
      int* p = NULL;
      *p = 42;
    }
  }
}

unsigned wraparound_add_one_byte(uint8_t x) { return (uint8_t)(x + 1); }

void summary_byte_cast_bad() {
  unsigned u = wraparound_add_one_byte(255);
  if (u + (UINT32_MAX - 255U)) {
    int* p = NULL;
    *p = 42;
  }
}

void summary_byte_cast_ok() {
  unsigned u = wraparound_add_one_byte(255);
  if (!(u + (UINT32_MAX - 255U))) {
    int* p = NULL;
    *p = 42;
  }
}

// stores the frontend does not convert: [b] is 1, [s] is 0, [r] is 2^53, [c] is -56
void bool_store_bad() {
  _Bool b = 5;
  unsigned u = b;
  if (u + 4294967291U) {
    int* p = NULL;
    *p = 42;
  }
}

void bool_store_ok() {
  _Bool b = 5;
  unsigned u = b;
  if (!(u + 4294967291U)) {
    int* p = NULL;
    *p = 42;
  }
}

void uint8_compound_shift_bad() {
  uint8_t s = 1;
  s <<= 8;
  unsigned u = s;
  if (u + 4294967040U) {
    int* p = NULL;
    *p = 42;
  }
}

void uint8_compound_shift_ok() {
  uint8_t s = 1;
  s <<= 8;
  unsigned u = s;
  if (!(u + 4294967040U)) {
    int* p = NULL;
    *p = 42;
  }
}

void double_store_bad() {
  uint64_t big = 9007199254740993ULL;
  double d = big;
  uint64_t r = d;
  if (r + 18437736874454810623ULL) {
    int* p = NULL;
    *p = 42;
  }
}

void double_store_ok() {
  uint64_t big = 9007199254740993ULL;
  double d = big;
  uint64_t r = d;
  if (!(r + 18437736874454810623ULL)) {
    int* p = NULL;
    *p = 42;
  }
}

void signed_char_compound_widened_bad() {
  signed char c = 100;
  c += 100;
  unsigned u = c;
  if (u + 4294967096U) {
    int* p = NULL;
    *p = 42;
  }
}

void signed_char_compound_widened_ok() {
  signed char c = 100;
  c += 100;
  unsigned u = c;
  if (!(u + 4294967096U)) {
    int* p = NULL;
    *p = 42;
  }
}

signed char get_signed_char(void);

// [d] is -128 once [c] is known to be 127
void pruned_signed_char_compound_bad() {
  signed char c = get_signed_char();
  signed char d = c;
  d += 1;
  if (c == 127) {
    unsigned u = d;
    if (u + (UINT32_MAX - 127U)) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void pruned_signed_char_compound_ok() {
  signed char c = get_signed_char();
  signed char d = c;
  d += 1;
  if (c == 127) {
    unsigned u = d;
    if (!(u + (UINT32_MAX - 127U))) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// a left shift past [int], whose type Pulse does not know: [z] is 2^32 - 16
void widened_shift_bad() {
  unsigned x = UINT_MAX;
  uint64_t z = x << 4;
  if (z + 18446744004990074896ULL) {
    int* p = NULL;
    *p = 42;
  }
}

void widened_shift_ok() {
  unsigned x = UINT_MAX;
  uint64_t z = x << 4;
  if (!(z + 18446744004990074896ULL)) {
    int* p = NULL;
    *p = 42;
  }
}
