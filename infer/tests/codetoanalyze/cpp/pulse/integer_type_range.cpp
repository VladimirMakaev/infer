/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Known false positives. Pulse can accept an equality between an integer value and a constant
// outside the value's type range, so an unsigned char read as an int can still equal -1. Its range
// reasoning also misses the unsigned conjunctions below, so an unsigned value can be non-zero and
// at most zero at once. The FP_ rows disappear when Pulse models typed integer conversions and
// these ranges. That change must keep the _bad controls, whose paths are feasible (a signed char
// that is -1, unsigned wrap-around, a sign-changing cast, the same cast inside a callee), and the
// _ok twins, which are silent already.

namespace integer_type_range {

unsigned char unknown_uchar();
signed char unknown_schar();
unsigned short unknown_ushort();
unsigned int unknown_uint();
bool unknown_bool();
void use_uint(unsigned int x);

struct Counter {
  unsigned long count;
};
Counter& unknown_counter();

// Revisit with typed integer conversions: an unsigned char read as an int is never -1.
void FP_uchar_as_int_equals_minus_one_ok() {
  unsigned char a = unknown_uchar();
  if ((int)a == -1) {
    int* p = nullptr;
    *p = 42;
  }
}

// Revisit with typed integer conversions: an unsigned char read as an int is never 256.
void FP_uchar_as_int_equals_256_ok() {
  unsigned char a = unknown_uchar();
  if ((int)a == 256) {
    int* p = nullptr;
    *p = 42;
  }
}

// Revisit with typed integer conversions: a signed char read as an int is never -129.
void FP_schar_as_int_equals_minus_129_ok() {
  signed char s = unknown_schar();
  if ((int)s == -129) {
    int* p = nullptr;
    *p = 42;
  }
}

// Revisit with typed integer conversions: an unsigned short read as an int is never -1.
void FP_ushort_as_int_equals_minus_one_ok() {
  unsigned short a = unknown_ushort();
  if ((int)a == -1) {
    int* p = nullptr;
    *p = 42;
  }
}

// Revisit with typed integer conversions: an unsigned int widened to long long is never -1.
void FP_uint_as_long_long_equals_minus_one_ok() {
  unsigned int u = unknown_uint();
  if ((long long)u == -1) {
    int* p = nullptr;
    *p = 42;
  }
}

// Revisit with typed integer conversions: the promoted unsigned char is never -1.
void FP_uchar_promoted_equals_minus_one_ok() {
  unsigned char a = unknown_uchar();
  if (a == -1) {
    int* p = nullptr;
    *p = 42;
  }
}

// Revisit with typed integer conversions: an int copied from an unsigned char is never -1.
void FP_uchar_copied_to_int_equals_minus_one_ok() {
  unsigned char a = unknown_uchar();
  int x = a;
  if (x == -1) {
    int* p = nullptr;
    *p = 42;
  }
}

// Revisit with typed integer conversions: a bool read as an int is never 2.
void FP_bool_as_int_equals_2_ok() {
  bool b = unknown_bool();
  if ((int)b == 2) {
    int* p = nullptr;
    *p = 42;
  }
}

// Revisit with typed integer conversions: an unsigned value that is not 0 is above 0.
void FP_unsigned_nonzero_and_at_most_zero_ok() {
  unsigned int n = unknown_uint();
  if (n != 0 && n <= 0) {
    int* p = nullptr;
    *p = 42;
  }
}

// Revisit with typed integer conversions: the same guard with the tests swapped.
void FP_unsigned_at_most_zero_and_nonzero_ok() {
  unsigned int n = unknown_uint();
  if (n <= 0 && n != 0) {
    int* p = nullptr;
    *p = 42;
  }
}

// Revisit with typed integer conversions: an unsigned value that is not 0 is at least 1.
void FP_unsigned_nonzero_and_below_one_ok() {
  unsigned int n = unknown_uint();
  if (n != 0 && n < 1) {
    int* p = nullptr;
    *p = 42;
  }
}

// Revisit with typed integer conversions: the same for an unsigned field, such as a size.
void FP_unsigned_field_nonzero_and_at_most_zero_ok() {
  Counter& c = unknown_counter();
  unsigned long n = c.count;
  if (n != 0 && n <= 0) {
    int* p = nullptr;
    *p = 42;
  }
}

void uchar_as_int_negative_ok() {
  unsigned char a = unknown_uchar();
  if ((int)a < 0) {
    int* p = nullptr;
    *p = 42;
  }
}

void uchar_as_int_above_255_ok() {
  unsigned char a = unknown_uchar();
  if ((int)a > 255) {
    int* p = nullptr;
    *p = 42;
  }
}

// a signed char can be -1
void schar_as_int_equals_minus_one_bad() {
  signed char s = unknown_schar();
  if ((int)s == -1) {
    int* p = nullptr;
    *p = 42;
  }
}

// n - 1 wraps around to the largest unsigned int when n is 0
void unsigned_minus_one_then_zero_bad() {
  unsigned int n = unknown_uint();
  unsigned int last = n - 1;
  use_uint(last);
  if (n == 0) {
    int* p = nullptr;
    *p = 42;
  }
}

// the largest unsigned int converts to -1
void uint_as_int_equals_minus_one_bad() {
  unsigned int r = unknown_uint();
  if ((int)r == -1) {
    int* p = nullptr;
    *p = 42;
  }
}

// 255 converts to -1
void uchar_as_schar_equals_minus_one_bad() {
  signed char s = (signed char)unknown_uchar();
  if (s == -1) {
    int* p = nullptr;
    *p = 42;
  }
}

static int as_int(unsigned int r) { return (int)r; }

void uint_as_int_in_callee_equals_minus_one_bad() {
  unsigned int r = unknown_uint();
  if (as_int(r) == -1) {
    int* p = nullptr;
    *p = 42;
  }
}

} // namespace integer_type_range
