/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdlib.h>

// a floating literal converted to an integer type is truncated towards zero

void float_literal_to_int_bad() {
  int i = (int)2.5;
  int* p = NULL;
  if (i == 2) {
    *p = 1;
  }
}

void float_literal_to_int_ok() {
  int i = (int)2.5;
  int* p = NULL;
  if (i != 2) {
    *p = 1;
  }
}

void implicit_negative_literal_to_int_bad() {
  long l = -7.75;
  int* p = NULL;
  if (l == -7) {
    *p = 1;
  }
}

void implicit_negative_literal_to_int_ok() {
  long l = -7.75;
  int* p = NULL;
  if (l != -7) {
    *p = 1;
  }
}

void negative_fraction_to_unsigned_bad() {
  unsigned u = (unsigned)-0.5;
  int* p = NULL;
  if (u == 0) {
    *p = 1;
  }
}

// the float literal 16777217.0f is the float 16777216
void float_suffix_literal_to_int_bad() {
  int i = (int)16777217.0f;
  int* p = NULL;
  if (i == 16777216) {
    *p = 1;
  }
}

void float_suffix_literal_to_int_ok() {
  int i = (int)16777217.0f;
  int* p = NULL;
  if (i != 16777216) {
    *p = 1;
  }
}

// FN: the float literal 1073741952.0f is read from its nine digits as
// 1073741950, which the analyses also use when it is compared, so it is not
// folded
void FN_ten_digit_float_literal_to_int_bad() {
  int i = (int)1073741952.0f;
  int* p = NULL;
  if (i == 1073741952) {
    *p = 1;
  }
}

void ten_digit_float_literal_compared_bad() {
  int i = (int)1073741952.0f;
  int* p = NULL;
  if (i == 1073741952.0f) {
    *p = 1;
  }
}

void ten_digit_float_literal_compared_ok() {
  int i = (int)1073741952.0f;
  int* p = NULL;
  if (i != 1073741952.0f) {
    *p = 1;
  }
}

// a floating literal converted to bool tells whether it is non-zero

void float_literal_to_bool_bad() {
  _Bool b = 0.5;
  int* p = NULL;
  if (b == 1) {
    *p = 1;
  }
}

void float_literal_to_bool_ok() {
  _Bool b = 0.5;
  int* p = NULL;
  if (b != 1) {
    *p = 1;
  }
}

void zero_literal_to_bool_ok() {
  _Bool b = (_Bool)-0.0;
  int* p = NULL;
  if (b) {
    *p = 1;
  }
}

// reported whatever the conversion gives
void null_dereference_before_conversion_bad() {
  int* p = NULL;
  *p = 1;
  int i = (int)2.5;
}

// the conversion of a value that is not a literal is not modelled: an explicit
// conversion to an integer type keeps assuming that the value is an integer

void explicit_conversion_keeps_integer_assumption_ok(double d) {
  int* p = NULL;
  if ((int)d != 0) {
    if (d > 0 && d < 1) {
      *p = 1;
    }
  }
}

void explicit_conversion_of_fraction_ok() {
  double d = 2.5;
  int* p = NULL;
  if ((int)d != 2) {
    *p = 1;
  }
}

// FN: the conversion of a value that is not a literal is not modelled, and
// assuming that 2.5 is an integer drops the path
void FN_explicit_conversion_of_fraction_bad() {
  double d = 2.5;
  int* p = NULL;
  if ((int)d == 2) {
    *p = 1;
  }
}

// The analyses compute floating arithmetic exactly, without rounding:
// (1e16 + 2.5) - 1e16 is 2.5 for them and 2 at run time.
// TODO(design-pulse-floating-model): round floating arithmetic as at run time.

// a literal converted to an integer that is converted back to a floating type,
// here for the comparison, is not folded
void converted_literal_against_floating_arithmetic_bad() {
  int* p = NULL;
  if ((int)2.5 == (1e16 + 2.5) - 1e16) {
    *p = 1;
  }
}

void converted_literal_against_floating_arithmetic_ok() {
  int* p = NULL;
  if ((int)2.5 != (1e16 + 2.5) - 1e16) {
    *p = 1;
  }
}

// FP: a stored converted literal disagrees with the run in the same way as the
// integer it is converted to does when written directly (the cases below)
void FP_stored_literal_against_floating_arithmetic_ok() {
  int i = (int)2.5;
  int* p = NULL;
  if (i != (1e16 + 2.5) - 1e16) {
    *p = 1;
  }
}

void FN_integer_against_floating_arithmetic_bad() {
  int* p = NULL;
  if (2 == (1e16 + 2.5) - 1e16) {
    *p = 1;
  }
}

void FP_integer_against_floating_arithmetic_ok() {
  int* p = NULL;
  if (2 != (1e16 + 2.5) - 1e16) {
    *p = 1;
  }
}

void FP_stored_integer_against_floating_arithmetic_ok() {
  int i = 2;
  int* p = NULL;
  if (i != (1e16 + 2.5) - 1e16) {
    *p = 1;
  }
}

void FP_stored_integer_against_floating_variables_ok() {
  int i = 2;
  double big = 1e16;
  int* p = NULL;
  if (i != (big + 2.5) - big) {
    *p = 1;
  }
}

// The analyses do not round a conversion from an integer to a floating type
// either: (float)16777219 is 16777220 at run time. A literal converted to an
// integer inside such a conversion is not folded.

void float_round_trip_bad() {
  int* p = NULL;
  if ((int)(float)(int)16777219.5 > 16777219) {
    *p = 1;
  }
}

void float_round_trip_ok() {
  int* p = NULL;
  if ((int)(float)(int)16777219.5 <= 16777219) {
    *p = 1;
  }
}

void small_literal_round_trip_bad() {
  int* p = NULL;
  if ((int)(float)((int)3.5 + 16777216) > 16777219) {
    *p = 1;
  }
}

void small_literal_round_trip_ok() {
  int* p = NULL;
  if ((int)(float)((int)3.5 + 16777216) <= 16777219) {
    *p = 1;
  }
}

// FN: storing 16777219.5 into an integer drops the path
void FN_stored_float_round_trip_bad() {
  int i = (int)(float)(int)16777219.5;
  int* p = NULL;
  if (i == 16777220) {
    *p = 1;
  }
}

void stored_float_round_trip_ok() {
  int i = (int)(float)(int)16777219.5;
  int* p = NULL;
  if (i != 16777220) {
    *p = 1;
  }
}

void FN_integer_round_trip_bad() {
  int* p = NULL;
  if ((int)(float)16777219 > 16777219) {
    *p = 1;
  }
}

void FP_integer_round_trip_ok() {
  int* p = NULL;
  if ((int)(float)16777219 <= 16777219) {
    *p = 1;
  }
}

// FN, FP: a converted literal stored first is folded, and its later conversion
// to a floating type is not rounded, as for the integer written directly (the
// case below)
void FN_stored_literal_converted_later_bad() {
  int i = (int)3.5;
  float f = i + 16777216;
  int* p = NULL;
  if ((int)f > 16777219) {
    *p = 1;
  }
}

void FP_stored_literal_converted_later_ok() {
  int i = (int)3.5;
  float f = i + 16777216;
  int* p = NULL;
  if ((int)f <= 16777219) {
    *p = 1;
  }
}

void FP_stored_integer_converted_later_ok() {
  int i = 3;
  float f = i + 16777216;
  int* p = NULL;
  if ((int)f <= 16777219) {
    *p = 1;
  }
}

// FN: a literal converted by a narrowing conversion first is not folded, and
// assuming that 2.5 is an integer drops the path
void FN_narrowed_literal_to_int_bad() {
  int i = (int)(float)2.5;
  int* p = NULL;
  if (i == 2) {
    *p = 1;
  }
}
