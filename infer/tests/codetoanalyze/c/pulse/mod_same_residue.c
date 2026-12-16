/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// `%` truncates: a remainder has the sign of its dividend. `(x + c1) % m` and `(x + c2) % m`,
// with `m` dividing `c2 - c1`, are zero together, and equal when the sign of one shows that
// both dividends have it; not in general: `-1 % 2` is -1 but `(-1 + 2) % 2` is 1.

int mod_same_residue_unknown(void);
unsigned mod_same_residue_unknown_unsigned(void);

// --- loops ---------------------------------------------------------------------------------

// 3, 1, -1: -1 % 2 is -1, so the loop exits
void odd_decrement_ok(int x) {
  while (x % 2 > 0)
    x -= 2;
}

// -3, -1, 1: 1 % 2 is 1, so the loop exits
void negative_rem_incr_ok(int x) {
  while (x % 2 < 0)
    x += 2;
}

// a positive dividend that grows keeps its remainder
void positive_rem_incr_bad(int x) {
  while (x % 4 > 0)
    x += 4;
}

// a negative dividend that shrinks keeps its remainder
void negative_rem_decr_bad(int x) {
  while (x % 4 < 0)
    x -= 4;
}

// zero stays zero whatever the sign
void multiple_of_four_decr_bad(int x) {
  while (x % 4 == 0)
    x -= 4;
}

// and so does non-zero
void not_multiple_of_four_decr_bad(int x) {
  while (x % 4 != 0)
    x -= 4;
}

// FN: this does not terminate either, but the remainders are related only for a power of two,
// the divisors whose remainders survive an unsigned wrap (see the end of this file)
void FN_multiple_of_three_incr_bad(int x) {
  while (x % 3 == 0)
    x += 3;
}

// --- a remainder learned after both are computed --------------------------------------------

void learned_zero_ok(void) {
  int x = mod_same_residue_unknown();
  int r2 = (x + 4) % 4;
  int r1 = x % 4;
  if (r1 == 0 && r2 != 0) {
    int* p = 0;
    *p = 1;
  }
}

void learned_zero_bad(void) {
  int x = mod_same_residue_unknown();
  int r2 = (x + 4) % 4;
  int r1 = x % 4;
  if (r1 == 0 && r2 == 0) {
    int* p = 0;
    *p = 1;
  }
}

void learned_nonzero_ok(void) {
  int x = mod_same_residue_unknown();
  int r2 = (x + 4) % 4;
  int r1 = x % 4;
  if (r1 != 0 && r2 == 0) {
    int* p = 0;
    *p = 1;
  }
}

void learned_positive_ok(void) {
  int x = mod_same_residue_unknown();
  int r2 = (x + 4) % 4;
  int r1 = x % 4;
  if (r1 == 1 && r2 != 1) {
    int* p = 0;
    *p = 1;
  }
}

void learned_positive_bound_ok(void) {
  int x = mod_same_residue_unknown();
  int r2 = (x + 4) % 4;
  int r1 = x % 4;
  if (r1 > 0 && r2 != r1) {
    int* p = 0;
    *p = 1;
  }
}

// x = -1: x % 4 is -1 and (x + 4) % 4 is 3
void learned_negative_bound_bad(void) {
  int x = mod_same_residue_unknown();
  int r2 = (x + 4) % 4;
  int r1 = x % 4;
  if (r1 < 0 && r2 != r1) {
    int* p = 0;
    *p = 1;
  }
}

// x = -3: x % 4 is -3 and (x + 4) % 4 is 1
void learned_negative_sign_change_bad(void) {
  int x = mod_same_residue_unknown();
  int r2 = (x + 4) % 4;
  int r1 = x % 4;
  if (r1 == -3 && r2 == 1) {
    int* p = 0;
    *p = 1;
  }
}

// --- unsigned wrap --------------------------------------------------------------------------

// x = 4294967293: x % 3 is 1, and x + 3 wraps to 0
void unsigned_wrap_mod3_bad(void) {
  unsigned x = mod_same_residue_unknown_unsigned();
  if (x % 3 == 1) {
    unsigned y = x + 3;
    if (y % 3 == 0) {
      int* p = 0;
      *p = 1;
    }
  }
}

// 4 divides 2^32, so a wrap keeps the remainder
void unsigned_wrap_mod4_ok(void) {
  unsigned x = mod_same_residue_unknown_unsigned();
  if (x % 4 == 1) {
    unsigned y = x + 4;
    if (y % 4 == 0) {
      int* p = 0;
      *p = 1;
    }
  }
}

void unsigned_mod4_bad(void) {
  unsigned x = mod_same_residue_unknown_unsigned();
  if (x % 4 == 1) {
    unsigned y = x + 4;
    if (y % 4 == 1) {
      int* p = 0;
      *p = 1;
    }
  }
}
