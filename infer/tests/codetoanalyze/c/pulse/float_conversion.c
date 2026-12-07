/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdlib.h>

int int_source(void);
float float_source(void);
void sink_int(int);

// conversion to an integer type truncates towards zero

void float_to_int_constant_bad() {
  int i = (int)2.5;
  int* p = NULL;
  if (i == 2) {
    *p = 1;
  }
}

void float_to_int_constant_ok() {
  int i = (int)2.5;
  int* p = NULL;
  if (i != 2) {
    *p = 1;
  }
}

// FN: Pulse knows the operand only by its own computation, which need not be its value at run
// time, so the conversion keeps it as before, and storing a non-integer into an int drops the path
void FN_float_to_int_known_value_bad() {
  double d = -2.5;
  int i = d;
  int* p = NULL;
  if (i == -2) {
    *p = 1;
  }
}

void float_to_int_known_value_ok() {
  double d = -2.5;
  int i = d;
  int* p = NULL;
  if (i != -2) {
    *p = 1;
  }
}

// FN: Pulse knows the operand only by its own computation, which need not be its value at run
// time, so the conversion keeps it as before, and storing a non-integer into an int drops the path
void FN_store_converted_float_bad() {
  double d = 2.75;
  int i = d;
  int* p = NULL;
  *p = i;
}

// FN: Pulse knows the operand only by its own computation, which need not be its value at run
// time, so the conversion keeps it as before, and storing a non-integer into an int drops the path
void FN_conditional_float_to_int_bad(int c) {
  int i = c ? 2.5 : 3.5;
  int* p = NULL;
  if (i == 2 || i == 3) {
    *p = 1;
  }
}

// conversion to a floating type rounds to the nearest value, ties to even

void int_to_float_known_value_bad() {
  int x = 16777217;
  float f = x;
  int* p = NULL;
  if (f == 16777216.0f) {
    *p = 1;
  }
}

void int_to_float_tie_to_even_bad() {
  int x = 16777219;
  float f = x;
  int* p = NULL;
  if (f == 16777220.0f) {
    *p = 1;
  }
}

// FP: the truncation of an inexact rounding is not bounded
void FP_int_to_float_constant_ok() {
  int d = (int)(float)16777217 - 16777216;
  int* p = NULL;
  if (d == 1) {
    *p = 1;
  }
}

void int_to_float_constant_bad() {
  int d = (int)(float)16777217 - 16777216;
  int* p = NULL;
  if (d == 0) {
    *p = 1;
  }
}

// FN: Pulse knows the operand only by its own computation, which need not be its value at run
// time, so the conversion keeps it as before
void FN_double_to_float_bad() {
  double d = 0.1;
  float f = d;
  int* p = NULL;
  if (f != d) {
    *p = 1;
  }
}

// FP: the rounding mode is not known, so an inexact conversion of a value that is not shown to be
// an exact integer has any result
void FP_double_to_float_ok() {
  double d = 0.1;
  float f = d;
  int* p = NULL;
  if (f == d) {
    *p = 1;
  }
}

void float_to_double_ok() {
  float f = 0.1f;
  double d = f;
  int* p = NULL;
  if (d != f) {
    *p = 1;
  }
}

// the pointer is chosen by a guard that holds at run time: realloc(p, 0) can still return null

void float_guard_before_realloc_bad() {
  int x = 16777217;
  int* p = NULL;
  if ((int)(float)x != x) {
    p = malloc(sizeof(*p));
    if (!p) {
      return;
    }
  }
  int* q = realloc(p, 0);
  *q = 1;
  free(q);
}

void float_guard_bad() {
  int x = 16777217;
  int* p = NULL;
  if ((int)(float)x != x) {
    *p = 1;
  }
}

// FP: the truncation of an inexact rounding is not bounded
void FP_float_guard_ok() {
  int x = 16777217;
  int* p = NULL;
  if ((int)(float)x == x) {
    *p = 1;
  }
}

// conversion to bool tells whether the value is non-zero

void float_to_bool_bad() {
  double d = 0.5;
  _Bool b = d;
  int* p = NULL;
  if (b == 1) {
    *p = 1;
  }
}

void float_to_bool_ok() {
  double d = 0.5;
  _Bool b = d;
  int* p = NULL;
  if (b != 1) {
    *p = 1;
  }
}

void unknown_float_to_bool_ok(double d) {
  _Bool b = d;
  int* p = NULL;
  if (d == 0.5 && b != 1) {
    *p = 1;
  }
}

// conversions of a value not known when converted

void convert_unknown_twice_ok(double d) {
  int a = (int)d;
  int b = (int)d;
  int* p = NULL;
  if (a != b) {
    *p = 1;
  }
}

// FN: the truncation of a value that becomes a constant later is that constant, as before, so
// the path where it is not an integer is dropped
void FN_convert_before_known_bad(double d) {
  int a = (int)d;
  if (d == 2.5) {
    int b = (int)d;
    int* p = NULL;
    if (a == b) {
      *p = 1;
    }
  }
}

void convert_before_known_ok(double d) {
  int a = (int)d;
  if (d == 2.5) {
    int b = (int)d;
    int* p = NULL;
    if (a != b) {
      *p = 1;
    }
  }
}

// FN: the truncation of a value that becomes a constant later is that constant, as before, so
// the path where it is not an integer is dropped
void FN_convert_then_known_bad(double d) {
  int a = (int)d;
  int* p = NULL;
  if (d == 2.5 && a == 2) {
    *p = 1;
  }
}

void convert_then_known_ok(double d) {
  int a = (int)d;
  int* p = NULL;
  if (d == 2.5 && a != 2) {
    *p = 1;
  }
}

// FP: the rounding mode is not known, so an inexact conversion of a value that is not shown to be
// an exact integer has any result
void FP_round_then_known_ok(int x) {
  float f = x;
  int* p = NULL;
  if (x == 16777217 && f != 16777216.0f) {
    *p = 1;
  }
}

void round_before_known_bad(int x) {
  float a = x;
  if (x == 16777217) {
    float b = x;
    int* p = NULL;
    if (a == b) {
      *p = 1;
    }
  }
}

// relations between the converted value and its operand

void int_to_float_keeps_sign_ok(int n) {
  int x = 0;
  int* p = NULL;
  if (n > 0) {
    p = &x;
  }
  float f = n;
  if (f > 0) {
    *p = 1;
  }
}

void float_to_int_keeps_order_beyond_one_ok(double d) {
  int x = 0;
  int* p = NULL;
  int n = (int)d;
  if (n > 0) {
    p = &x;
  }
  if (d >= 2.0) {
    *p = 1;
  }
}

void float_to_int_keeps_order_ok(double d) {
  int x = 0;
  int* p = NULL;
  int n = (int)d;
  if (n > 0) {
    p = &x;
  }
  if (d >= 1.0) {
    *p = 1;
  }
}

// the converted value keeps the taint of the operand

void taint_float_to_int_bad() {
  float f = float_source();
  sink_int((int)f);
}

void taint_known_float_to_int_bad() {
  float f = float_source();
  if (f == 2.5f) {
    sink_int((int)f);
  }
}

void taint_int_to_float_bad() {
  int s = int_source();
  float f = s;
  sink_int((int)f);
}

void taint_float_to_bool_bad() {
  float f = float_source();
  _Bool b = f;
  sink_int(b);
}

void float_to_int_order_before_conversion_ok(double d) {
  int* p = NULL;
  if (d >= 1.0) {
    int n = (int)d;
    if (n <= 0) {
      *p = 1;
    }
  }
}

// Pulse reads d > 0.5 as d >= 1.5, which must not decide the truncation
void float_to_int_fraction_bad(double d) {
  int n = (int)d;
  int* p = NULL;
  if (d > 0.5 && n == 0) {
    *p = 1;
  }
}

// FN: the truncation of a value that becomes a constant later is that constant, as before, so
// the path where it is not an integer is dropped
void FN_float_to_int_half_bad(double d) {
  int n = (int)d;
  int* p = NULL;
  if (n == 0 && d == 0.5) {
    *p = 1;
  }
}

// a conversion assumes nothing of its operand

void unused_conversion_then_guard_bad(int x) {
  float f = (float)x;
  (void)f;
  int* p = NULL;
  if (x == 16777217) {
    *p = 1;
  }
}

void conversion_known_later_bad(int x) {
  float f = (float)x;
  int* p = NULL;
  if (x == 16777217 && f == 16777216.0f) {
    *p = 1;
  }
}

// an integral conversion below a floating one is a conversion of its own

void unsigned_then_double_then_float_bad(void) {
  int x = -1;
  int* p = NULL;
  if ((float)(double)(unsigned)x > 0.0f) {
    *p = 1;
  }
}

void unsigned_then_double_then_float_ok(void) {
  int x = -1;
  int* p = NULL;
  if ((float)(double)(unsigned)x < 0.0f) {
    *p = 1;
  }
}

void unsigned_then_double_split_bad(void) {
  int x = -1;
  double d = (double)(unsigned)x;
  int* p = NULL;
  if ((float)d > 0.0f) {
    *p = 1;
  }
}

void unsigned_then_float_then_int_bad(void) {
  int x = -1;
  int* p = NULL;
  if ((int)(float)(unsigned char)x == 255) {
    *p = 1;
  }
}

void float_to_int_strict_above_ok(double d) {
  int x = 0;
  int* p = NULL;
  if (d >= 1.0) {
    p = &x;
  }
  if ((int)d > 0) {
    *p = 1;
  }
}

void float_to_int_strict_below_ok(double d) {
  int x = 0;
  int* p = NULL;
  if (d <= -1.0) {
    p = &x;
  }
  if ((int)d < 0) {
    *p = 1;
  }
}

// the value of a floating computation at run time is not the exact one that Pulse computes

static double cancellation(double big) {
  double plus_half = big + 0.5;
  return plus_half - big;
}

void narrowed_double_arithmetic_bad(void) {
  double d = 16777217.0 + cancellation(0x1p52);
  float f = (float)d;
  int* p = NULL;
  if (f < 16777218.0f) {
    *p = 1;
  }
}

// a rounding of an exact integer has one of the two neighbouring values of the type

void impossible_float_value_ok(void) {
  int x = 33554433;
  float f = (float)x;
  int* p = NULL;
  if ((double)f == 33554434.0) {
    *p = 1;
  }
}

void possible_float_value_bad(void) {
  int x = 33554433;
  float f = (float)x;
  int* p = NULL;
  if ((double)f == 33554436.0) {
    *p = 1;
  }
}

// the format of long double is not known: its conversions stay as they were

void exact_long_double_ok(void) {
  long long x = 9007199254740993LL;
  long double wide = (long double)x;
  long long y = (long long)wide;
  int* p = NULL;
  if (y == 9007199254740992LL) {
    *p = 1;
  }
}
