/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <limits.h>
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>

// comparisons of a value converted to an unsigned type with a constant of at least 2^(n-1)

_Static_assert((unsigned)-4294967297LL == 4294967295u, "wraps more than once");
_Static_assert((unsigned)INT_MIN == 0x80000000u, "INT_MIN converts to 2^31");
_Static_assert((unsigned)-3000000001LL == 1294967295u, "wraps once below INT_MIN");
_Static_assert((unsigned)-3000000000LL == 1294967296u, "wraps once below INT_MIN");
_Static_assert((unsigned)-4294967298LL == 4294967294u, "wraps twice");
_Static_assert((unsigned)-8589934591LL == 1u, "wraps twice");
_Static_assert((unsigned)(short)-3000000001LL == 4294943231u, "narrows, then wraps");
_Static_assert((unsigned)(short)-3000000000LL == 4294943232u, "narrows, then wraps");
_Static_assert((unsigned)(short)-1 > 0x80000000u, "a negative short converts above 2^31");
_Static_assert((unsigned long)-1 > 0x8000000000000000UL, "a negative int converts above 2^63");

int unsigned_comparison_int(void);
long long unsigned_comparison_long_long(void);
short unsigned_comparison_short(void);
signed char unsigned_comparison_signed_char(void);
int16_t unsigned_comparison_int16(void);

void unconditional_control_bad() {
  int* p = NULL;
  *p = 42;
}

// a constant operand is converted exactly, whatever its width

void wide_constant_above_bad() {
  long long x = -4294967297LL;
  if ((unsigned)x > 4294967294u) {
    int* p = NULL;
    *p = 42;
  }
}

void wide_constant_not_above_ok() {
  long long x = -4294967297LL;
  if ((unsigned)x <= 4294967294u) {
    int* p = NULL;
    *p = 42;
  }
}

// compared as [long long]: the operand is still converted to [unsigned] first
void wide_constant_long_long_comparison_bad() {
  long long x = -4294967297LL;
  if ((unsigned)x > 2147483649LL) {
    int* p = NULL;
    *p = 42;
  }
}

void wide_constant_long_long_comparison_ok() {
  long long x = -4294967297LL;
  if ((unsigned)x <= 2147483649LL) {
    int* p = NULL;
    *p = 42;
  }
}

// at 2^(n-1): INT_MIN converts to the constant itself

void int_min_at_half_bad() {
  int x = INT_MIN;
  if ((unsigned)x <= 0x80000000u) {
    int* p = NULL;
    *p = 42;
  }
}

void int_min_above_half_ok() {
  int x = INT_MIN;
  if ((unsigned)x > 0x80000000u) {
    int* p = NULL;
    *p = 42;
  }
}

void long_min_at_half_bad() {
  long x = LONG_MIN;
  if ((unsigned long)x <= 0x8000000000000000UL) {
    int* p = NULL;
    *p = 42;
  }
}

void long_min_above_half_ok() {
  long x = LONG_MIN;
  if ((unsigned long)x > 0x8000000000000000UL) {
    int* p = NULL;
    *p = 42;
  }
}

// the conversion of a pointer constant: 0x180000000 truncates to 2^31
void pointer_constant_at_half_bad() {
  int x = INT_MIN;
  if ((unsigned int)x <= (unsigned int)(void*)0x180000000UL) {
    int* p = NULL;
    *p = 42;
  }
}

void pointer_constant_above_half_ok() {
  int x = INT_MIN;
  if ((unsigned int)x > (unsigned int)(void*)0x180000000UL) {
    int* p = NULL;
    *p = 42;
  }
}

// a non-constant [int] operand at 2^(n-1): INT_MIN converts to the constant itself, but a narrower
// operand cannot hold it and Pulse does not know the operand's type there, so a negative operand
// keeps the rule for other operands when its converted value is to be at most 2^(n-1) (see the
// narrower operands below)

void FN_int_min_at_half_unknown_bad() {
  int x = unsigned_comparison_int();
  if ((unsigned)x <= 0x80000000u) {
    if (x == INT_MIN) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void int_min_above_half_unknown_ok() {
  int x = unsigned_comparison_int();
  if ((unsigned)x > 0x80000000u) {
    if (x == INT_MIN) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void FN_int_min_not_above_half_unknown_bad() {
  int x = unsigned_comparison_int();
  if ((unsigned)x > 0x80000000u) {
  } else if (x == INT_MIN) {
    int* p = NULL;
    *p = 42;
  }
}

void FN_half_at_least_int_min_unknown_bad() {
  int x = unsigned_comparison_int();
  if (0x80000000u >= (unsigned)x) {
    if (x == INT_MIN) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// a narrower operand, or an [int] at 2^63, never converts to 2^(n-1) itself: the converted value is
// at most 2^(n-1) exactly when the operand is non-negative

void short_at_half_negative_ok() {
  short s = unsigned_comparison_short();
  if ((unsigned)s <= 0x80000000u) {
    if (s < 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void short_at_half_non_negative_bad() {
  short s = unsigned_comparison_short();
  if ((unsigned)s <= 0x80000000u) {
    if (s >= 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void short_at_half_int_min_ok() {
  short s = unsigned_comparison_short();
  if ((unsigned)s <= 0x80000000u) {
    if (s == INT_MIN) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void short_not_above_half_int_min_ok() {
  short s = unsigned_comparison_short();
  if ((unsigned)s > 0x80000000u) {
  } else if (s == INT_MIN) {
    int* p = NULL;
    *p = 42;
  }
}

void short_at_half_below_short_min_ok() {
  short s = unsigned_comparison_short();
  if ((unsigned)s <= 0x80000000u) {
    if (s < SHRT_MIN) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void short_above_half_negative_bad() {
  short s = unsigned_comparison_short();
  if ((unsigned)s > 0x80000000u) {
    if (s < 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void signed_char_at_half_int_min_ok() {
  signed char c = unsigned_comparison_signed_char();
  if ((unsigned)c <= 0x80000000u) {
    if (c == INT_MIN) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void int16_at_half_negative_ok() {
  int16_t v = unsigned_comparison_int16();
  if ((uint32_t)v <= 0x80000000u) {
    if (v < 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void int_at_long_half_negative_ok() {
  int x = unsigned_comparison_int();
  if ((unsigned long)x <= 0x8000000000000000UL) {
    if (x < 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void int_at_long_half_non_negative_bad() {
  int x = unsigned_comparison_int();
  if ((unsigned long)x <= 0x8000000000000000UL) {
    if (x >= 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void int_at_long_half_long_min_ok() {
  int x = unsigned_comparison_int();
  if ((unsigned long)x <= 0x8000000000000000UL) {
    if ((long)x == LONG_MIN) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// the sign test: no negative [int] converts below 2^31
void below_half_negative_ok() {
  int x = unsigned_comparison_int();
  if ((unsigned)x < 0x80000000u) {
    if (x < 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void at_least_half_negative_bad() {
  int x = unsigned_comparison_int();
  if ((unsigned)x >= 0x80000000u) {
    if (x < 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// a non-constant [long long] operand

void long_long_below_high_bad() {
  long long x = unsigned_comparison_long_long();
  if ((unsigned)x < 0xf0000000u) {
    if (x == -3000000000LL) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// both values wrap once, to 1294967295 and 1294967296, below 2^31; at 2^31, an operand below
// INT_MIN keeps the rule for other operands: Pulse cannot tell it from the unconverted value of a
// narrowed operand (see narrowed_short_at_least_half_bad)
void FN_long_long_one_wrap_below_half_bad() {
  long long x = unsigned_comparison_long_long();
  if (x >= -3000000001LL && x <= -3000000000LL) {
    if ((unsigned)x < 0x80000000u) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void FP_long_long_one_wrap_at_least_half_ok() {
  long long x = unsigned_comparison_long_long();
  if (x >= -3000000001LL && x <= -3000000000LL) {
    if ((unsigned)x >= 0x80000000u) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// both values wrap twice, to 4294967294 and 4294967295
void long_long_two_wraps_at_least_half_bad() {
  long long x = unsigned_comparison_long_long();
  if (x >= -4294967298LL && x <= -4294967297LL) {
    if ((unsigned)x >= 0x80000000u) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void long_long_two_wraps_below_half_ok() {
  long long x = unsigned_comparison_long_long();
  if (x >= -4294967298LL && x <= -4294967297LL) {
    if ((unsigned)x < 0x80000000u) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// both values wrap twice, to 1 and 2
void long_long_two_wraps_below_high_bad() {
  long long x = unsigned_comparison_long_long();
  if (x >= -8589934591LL && x <= -8589934590LL) {
    if ((unsigned)x < 0xf0000000u) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void long_long_two_wraps_at_least_high_ok() {
  long long x = unsigned_comparison_long_long();
  if (x >= -8589934591LL && x <= -8589934590LL) {
    if ((unsigned)x >= 0xf0000000u) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// below -2^32, a non-constant operand is compared as if it wrapped once: both values convert to
// 4294967294 and 4294967295, not -2 and -1
void FN_long_long_two_wraps_above_high_bad() {
  long long x = unsigned_comparison_long_long();
  if (x >= -4294967298LL && x <= -4294967297LL) {
    if ((unsigned)x > 0xf0000000u) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void FP_long_long_two_wraps_not_above_high_ok() {
  long long x = unsigned_comparison_long_long();
  if (x >= -4294967298LL && x <= -4294967297LL) {
    if ((unsigned)x <= 0xf0000000u) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// an operand narrowed first: Pulse keeps its unconverted value, here below INT_MIN; both values
// convert to 4294943231 and 4294943232

void narrowed_short_at_least_half_bad() {
  long long x = unsigned_comparison_long_long();
  if (x >= -3000000001LL && x <= -3000000000LL) {
    if ((unsigned)(short)x >= 0x80000000u) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void narrowed_short_below_half_ok() {
  long long x = unsigned_comparison_long_long();
  if (x >= -3000000001LL && x <= -3000000000LL) {
    if ((unsigned)(short)x < 0x80000000u) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void stored_narrowed_short_at_least_half_bad() {
  long long x = unsigned_comparison_long_long();
  if (x >= -3000000001LL && x <= -3000000000LL) {
    short s = (short)x;
    if ((unsigned)s >= 0x80000000u) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void stored_narrowed_short_below_half_ok() {
  long long x = unsigned_comparison_long_long();
  if (x >= -3000000001LL && x <= -3000000000LL) {
    short s = (short)x;
    if ((unsigned)s < 0x80000000u) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// a constant of at least 2^32 is compared as [long long], above every converted value

void above_unsigned_range_bad() {
  long long x = unsigned_comparison_long_long();
  if ((unsigned)x < 5000000000LL) {
    int* p = NULL;
    *p = 42;
  }
}

void above_unsigned_range_ok() {
  long long x = unsigned_comparison_long_long();
  if ((unsigned)x > 5000000000LL) {
    int* p = NULL;
    *p = 42;
  }
}

// the operand is still evaluated, with its checks

typedef struct {
  int padding, member;
} UnsignedComparisonCell;

int above_unsigned_range_freed_operand_bad() {
  UnsignedComparisonCell* p = malloc(sizeof(UnsignedComparisonCell));
  if (!p) {
    return 0;
  }
  free(p);
  if ((unsigned)(uintptr_t)&p->member < 5000000000LL) {
    return 1;
  }
  return 0;
}

int above_unsigned_range_null_operand_bad() {
  UnsignedComparisonCell* p = NULL;
  if ((unsigned)(uintptr_t)&p->member < 5000000000LL) {
    return 1;
  }
  return 0;
}
