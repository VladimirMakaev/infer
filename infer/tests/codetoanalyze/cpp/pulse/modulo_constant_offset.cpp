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
//   z reducible      `(v + 4) % 3`  to  `(v + 1) % 3`   same sign problem
//   constant m first `6 % (v + 6)`  to  `v % 6`         reads the operands the wrong way round
//
// All three are applied, so the cases below that separate a rewrite from the real value are
// pinned as known false positives (FP_) and false negatives (FN_); they should flip once the
// two wrong rewrites are removed and the first is restricted to where it is valid. When `z` is
// already below `m`, as in `(v + 4) % 16`, the term is left alone: it is not `v`.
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

// FP: `guarded(1, -3)` is `1 % 3`, which is 1, so the guard below is false and the pointer is
// never null. Reducing the offset makes the dividend `-3 + 1`, and `-2 % 3` is `-2`, so the guard
// is taken and a null dereference reported that cannot happen.
void FP_deref_after_offset_check_ok() {
  int* p = &global;
  if (guarded(1, -3) != 1) {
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

// --- z already below m, the shape of an alignment check ----------------------------------------

int aligned_offset(int sum, int v) {
  if (sum != v + 4) {
    return 0;
  }
  return sum % 16;
}

// `aligned_offset(18, 14)` is `18 % 16`, which is 2, so the pointer is never null. Reading the
// remainder as `v`, that is `14`, took the guard; every value here is non-negative.
void deref_after_aligned_offset_check_ok() {
  int* p = &global;
  if (aligned_offset(18, 14) != 2) {
    p = nullptr;
  }
  *p = 1;
}

// TRUE POSITIVE: the same call the other way round: the value really is 2, so the pointer really
// is null.
void deref_after_aligned_offset_bad() {
  int* p = &global;
  if (aligned_offset(18, 14) == 2) {
    p = nullptr;
  }
  *p = 1;
}

// TRUE POSITIVE: `aligned_offset(20, 16)` is 4. Reading the remainder as `v` bounded `v` to -15
// to 15, so this call was treated as impossible and nothing after it was analysed.
void deref_after_aligned_offset_out_of_range_bad() {
  int* p = &global;
  if (aligned_offset(20, 16) == 4) {
    p = nullptr;
  }
  *p = 1;
}

// --- an alignment check on a pointer, then a loop from it ------------------------------------

// A view over N doubles that checks its pointer is aligned, as matrix libraries do in debug
// builds. Walking from the pointer re-expresses `p % 8 == 0` through the iterator as
// `(it + c) % 8 == 0` with `c` below 8. Read as `it == 0`, that made the second element's
// address null, and a null dereference was reported on every such loop.

template <int N>
struct Vec {
  double elems[N];
  const double* data() const { return elems; }
};

struct ElemIter {
  const double* p;
  const double& operator*() const { return *p; }
  ElemIter& operator++() {
    ++p;
    return *this;
  }
  bool operator!=(const ElemIter& other) const { return p != other.p; }
};

template <int N>
struct AlignedSpan {
  const double* ptr;
  explicit AlignedSpan(const double* p) : ptr(p) {
    if (reinterpret_cast<unsigned long>(p) % alignof(double) != 0) {
      __builtin_abort();
    }
  }
  ElemIter begin() const { return ElemIter{ptr}; }
  ElemIter end() const { return ElemIter{ptr + N}; }
};

double sum_aligned_span_ok(const Vec<9>& v) {
  AlignedSpan<9> span(v.data());
  double sum = 0;
  for (const double& x : span) {
    sum += x;
  }
  return sum;
}

double sum_aligned_pointer_loop_ok(const Vec<9>& v) {
  AlignedSpan<9> span(v.data());
  double sum = 0;
  for (const double* it = span.ptr; it != span.ptr + 9; ++it) {
    sum += *it;
  }
  return sum;
}

// TRUE POSITIVE: a null pointer passes the alignment check, so reading the first element is a
// null dereference. It is read through `begin()` alone: a loop would compute `end()`, that is
// `nullptr + 9`, before reaching the dereference.
double first_of_aligned_span_over_null_bad() {
  AlignedSpan<9> span(nullptr);
  return *span.begin();
}

// TRUE POSITIVE: the alignment check does not rule out null, so an explicit test for it still
// has a null branch.
void null_test_after_alignment_check_bad(const double* p) {
  AlignedSpan<9> span(p);
  int* q = &global;
  if (span.ptr == nullptr) {
    q = nullptr;
  }
  *q = 1;
}

// TRUE POSITIVE: two elements, so the loop exits and the dereference after it is reached. It is
// latent here and manifest in the caller. Without it, a change that made the loop's exit
// unreachable could pass for a fix of the cases above.
double deref_after_aligned_span_loop_bad(const Vec<2>& v) {
  AlignedSpan<2> span(v.data());
  double sum = 0;
  for (const double& x : span) {
    sum += x;
  }
  int* q = nullptr;
  *q = 1;
  return sum;
}

double call_deref_after_aligned_span_loop_bad() {
  Vec<2> v = {{1.0, 2.0}};
  return deref_after_aligned_span_loop_bad(v);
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
