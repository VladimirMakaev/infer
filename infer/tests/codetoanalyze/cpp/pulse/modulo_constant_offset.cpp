/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// `%` in C++ is truncated remainder: the result takes the sign of the dividend, so `-2 % 3` is
// `-2` and not `1`. The analyser simplifies `(v + z) % m` for constant `z` and `m`, and only
// one of the ways it does that is valid under truncated remainder:
//
//   m divides z      `(v + 2) % 2`  to  `v % 2`         right about zero, wrong value when
//                                                        `v + 2` and `v` differ in sign
//   z reducible      `(v + 4) % 3`  to  `(v + 1) % 3`   same sign problem; no longer applied
//   z already small  `(v + 4) % 16` to  `v`             drops the `%`, wrong for every sign
//   constant m first `6 % (v + 6)`  to  `v % 6`         reads the operands the wrong way round
//
// All four are applied, so the cases below that separate a rewrite from the real value are
// pinned as known false positives (FP_) and false negatives (FN_); they should flip once the
// three wrong rewrites are removed and the first is restricted to where it is valid.
//
// Reaching any of them takes more than writing `%`. A sum consumed directly by `%` is held as a
// single value, and none of them applies to it; that is `direct` below. An equality guard on the
// sum re-pivots it, so that the dividend is held as the offset expression again, and they do
// apply. Comparing an offset against a bound before using it is ordinary code, which is why
// these cases are written the way they are.

namespace modulo_constant_offset {

int global = 0;

// The dividend stays a single value here: this one is unaffected either way, and is the control
// for everything below.
int direct(int v) { return (v + 4) % 3; }

int guarded(int sum, int v) {
  if (sum == 123456) {
    return 0;
  }
  // the equality that re-pivots `sum` back onto `v`
  if (sum != v + 4) {
    return 0;
  }
  return sum % 3;
}

// --- z reducible ------------------------------------------------------------------------------

// `guarded(1, -3)` is `1 % 3`, which is 1, so the guard below is false and the pointer is never
// null. Reducing the offset made the dividend `-3 + 1`, and `-2 % 3` is `-2`, so the guard was
// taken and a null dereference reported that cannot happen.
void deref_after_offset_check_ok() {
  int* p = &global;
  if (guarded(1, -3) != 1) {
    p = nullptr;
  }
  *p = 1;
}

// The same call the other way round: the value really is 1, so the pointer really is null.
// Reducing the offset read it as -2 and hid the dereference; with the case above, this tells a
// fix that computes the value apart from one that only drops the path.
void deref_after_offset_check_bad() {
  int* p = &global;
  if (guarded(1, -3) == 1) {
    p = nullptr;
  }
  *p = 1;
}

// TRUE POSITIVE, routed around the rewrites: `direct(-3)` is `1 % 3`, which is 1, so the pointer
// really is null here. It reports whatever the rewrites do, which is what separates "a rewrite
// changed" from "this file stopped being analysed".
void deref_after_direct_offset_bad() {
  int* p = &global;
  if (direct(-3) == 1) {
    p = nullptr;
  }
  *p = 1;
}

// TRUE POSITIVE, routed through the same shape: `6 % 3` and `(2 + 1) % 3` are both 0, so the two
// readings agree and this must keep reporting. Without it, changing a rewrite could be mistaken
// for a fix when it had only made the whole path unreachable.
void deref_after_offset_check_positive_bad() {
  int* p = &global;
  if (guarded(6, 2) == 0) {
    p = nullptr;
  }
  *p = 1;
}

// Silent either way, and only by coincidence: `-1 % 3` is -1, and the reduced `(-5 + 1) % 3` is
// also -1 because both dividends are negative. Kept so that the case that does separate the two
// expressions is not read as the general result.
void offset_check_both_negative_ok() {
  int* p = &global;
  if (guarded(-1, -5) != -1) {
    p = nullptr;
  }
  *p = 1;
}

// Silent either way because the sentinel returns before reaching the `%` at all.
void offset_check_sentinel_ok() {
  int* p = &global;
  if (guarded(123456, 0) != 0) {
    p = nullptr;
  }
  *p = 1;
}

// --- z already small, the shape of an alignment check ------------------------------------------

int aligned_offset(int sum, int v) {
  if (sum != v + 4) {
    return 0;
  }
  return sum % 16;
}

// FP: `aligned_offset(18, 14)` is `18 % 16`, which is 2. Dropping the `%` makes it `14`, so the
// guard is taken. Every value here is non-negative: unlike the cases above, this one is wrong for
// any sign.
void FP_deref_after_aligned_offset_check_ok() {
  int* p = &global;
  if (aligned_offset(18, 14) != 2) {
    p = nullptr;
  }
  *p = 1;
}

// FN: the same call the other way round: the value really is 2, so the pointer really is null.
// Dropping the `%` hides it.
void FN_deref_after_aligned_offset_bad() {
  int* p = &global;
  if (aligned_offset(18, 14) == 2) {
    p = nullptr;
  }
  *p = 1;
}

// FN: `aligned_offset(20, 16)` is 4. Dropping the `%` leaves a range of -15 to 15 on `v` from the
// remainder, and 16 is outside it, so the call itself is treated as impossible and nothing after
// it is analysed: a lost report, not a wrong value.
void FN_deref_after_aligned_offset_out_of_range_bad() {
  int* p = &global;
  if (aligned_offset(20, 16) == 4) {
    p = nullptr;
  }
  *p = 1;
}

// --- m divides z, the rewrite that is valid about zero ---------------------------------------

int even_offset(int sum, int v) {
  if (sum != v + 2) {
    return 0;
  }
  return sum % 2;
}

// FP: `even_offset(1, -1)` is `1 % 2`, which is 1, but the rewrite makes it `-1 % 2`, which
// is -1, so the guard is taken. The rewrite gets right whether the remainder is zero -- what
// parity checks need -- and wrong its value when the dividend changes sign. Should go silent
// once the rewrite is restricted to where it is valid.
void FP_deref_after_even_offset_check_ok() {
  int* p = &global;
  if (even_offset(1, -1) != 1) {
    p = nullptr;
  }
  *p = 1;
}

// FN: the same call the other way round. The value really is 1, so the pointer really is null,
// and the rewrite hides it. Should report once the rewrite is restricted; with the case above,
// this tells a fix that computes the value apart from one that only drops the path.
void FN_deref_after_even_offset_bad() {
  int* p = &global;
  if (even_offset(1, -1) == 1) {
    p = nullptr;
  }
  *p = 1;
}

// TRUE POSITIVE through that rewrite where it is right: `4 % 2` and `2 % 2` are both 0.
void deref_after_even_offset_positive_bad() {
  int* p = &global;
  if (even_offset(4, 2) == 0) {
    p = nullptr;
  }
  *p = 1;
}

int offset_divisor(int d, int v) {
  if (d != v + 6) {
    return 0;
  }
  return 6 % d;
}

// FP: `offset_divisor(7, 1)` is `6 % 7`, which is 6. A constant DIVIDEND over an offset divisor
// is not the shape the rewrite is for: reading `6 % (v + 6)` as `(v + 6) % 6` makes it `1 % 6`,
// which is 1, and the guard is taken. Remainder is not commutative; that is wrong for any sign.
void FP_deref_after_offset_divisor_check_ok() {
  int* p = &global;
  if (offset_divisor(7, 1) != 6) {
    p = nullptr;
  }
  *p = 1;
}

// FN: the same call the other way round: the value really is 6, so the pointer really is null.
// Reading the operands the wrong way round hides it; with the case above, this tells a fix that
// computes the value apart from one that only drops the path.
void FN_deref_after_offset_divisor_bad() {
  int* p = &global;
  if (offset_divisor(7, 1) == 6) {
    p = nullptr;
  }
  *p = 1;
}

} // namespace modulo_constant_offset
