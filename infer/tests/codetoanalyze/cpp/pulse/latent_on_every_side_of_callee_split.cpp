/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A callee that tests a value of its caller splits the caller into one path per outcome, and a
// test inside a callee makes an error that depends on it latent. When the caller then reaches the
// same error on every outcome, the error does not depend on the test: it is reported once, where it
// happens.

#include <optional>

namespace latent_on_every_side_of_callee_split {

struct S {
  unsigned rank;
};

void unknown_effect();

int lambda_branch_on_formal_bad(const S& s) {
  unsigned rank = 7;
  auto f = [&](const S& v) { rank = v.rank > 100 ? 1 : 2; };
  f(s);
  int* p = nullptr;
  return *p;
}

int lambda_branch_on_capture_bad(const S& s) {
  unsigned rank = 7;
  auto f = [&]() { rank = s.rank > 100 ? 1 : 2; };
  f();
  int* p = nullptr;
  return *p;
}

unsigned pick(const S& v) { return v.rank > 100 ? 1 : 2; }

int plain_callee_branch_bad(const S& s) {
  unsigned rank = pick(s);
  int* p = nullptr;
  return *p;
}

void maybe_touch(const S& v) {
  if (v.rank > 100) {
    unknown_effect();
  }
}

int one_sided_callee_branch_bad(const S& s) {
  maybe_touch(s);
  int* p = nullptr;
  return *p;
}

// the caller's own test on the field comes first, then the callee's
int guarded_caller_then_callee_branch_bad(const S& s) {
  if (s.rank < 1000) {
    unsigned rank = pick(s);
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// controls that report without the change: the test is in the caller, there is no test, or the
// tested value is a constant

int caller_own_branch_bad(const S& s) {
  unsigned rank = s.rank > 100 ? 1 : 2;
  int* p = nullptr;
  return *p;
}

int lambda_without_branch_bad(const S& s) {
  unsigned rank = 7;
  auto f = [&](const S& v) { rank = v.rank; };
  f(s);
  int* p = nullptr;
  return *p;
}

int lambda_branch_on_concrete_bad() {
  S s{5};
  unsigned rank = 7;
  auto f = [&](const S& v) { rank = v.rank > 100 ? 1 : 2; };
  f(s);
  int* p = nullptr;
  return *p;
}

// a concrete caller still reports at its call, as before: the report at the origin (in
// lambda_branch_on_formal_bad) is added, the caller's own is kept
int concrete_caller_of_branch_on_formal_bad() {
  S s{5};
  return lambda_branch_on_formal_bad(s);
}

// a symbolic caller dereferences the null pointer too, on both sides of the same test one call
// further away: an attribution control, reported in lambda_branch_on_formal_bad only and not once
// more here (so neither _bad nor _ok)
int symbolic_caller_of_branch_on_formal(const S& s) { return lambda_branch_on_formal_bad(s); }

// only ONE outcome of the callee's test reaches the error: it stays latent here...
int global_cell = 0;

int* null_if_large(const S& v) { return v.rank > 100 ? nullptr : &global_cell; }

int deref_null_only_when_large_ok(const S& s) { return *null_if_large(s); }

// ...and the latent path survives: a large caller reports, a small one does not
int large_caller_of_deref_null_only_when_large_bad() {
  S s{200};
  return deref_null_only_when_large_ok(s);
}

int small_caller_of_deref_null_only_when_large_ok() {
  S s{5};
  return deref_null_only_when_large_ok(s);
}

// a defensive callee tests the pointer: only the null outcome can fail, and nothing in this
// function sets the pointer to null
void log_if_null(const int* q) {
  if (q == nullptr) {
    unknown_effect();
  }
}

int deref_after_defensive_check_ok(int* q) {
  log_if_null(q);
  return *q;
}

int null_caller_of_defensive_check_bad() {
  return deref_after_defensive_check_ok(nullptr);
}

// FN: a nested test in the callee. Its inner test is on a value private to each application of the
// callee, so the inner outcomes cannot be aligned and no two paths differ in one test only.
unsigned pick3(const S& v) { return v.rank > 100 ? 1 : (v.rank > 50 ? 2 : 3); }

int FN_three_way_callee_branch_bad(const S& s) {
  unsigned rank = pick3(s);
  int* p = nullptr;
  return *p;
}

// FN: each outcome dereferences a DIFFERENT null pointer: two errors, each reached on one outcome
// only
int FN_different_null_per_side_bad(const S& s) {
  int* p = nullptr;
  int* q = nullptr;
  if (pick(s) == 1) {
    return *p;
  }
  return *q;
}

// FN: four independent tests in callees give sixteen paths to the error. Any two paths differ in
// at least one test and share the other three, which come from callees too, so no single pair
// covers the error on its own; only one complementary pair is looked for.
int FN_four_independent_callee_tests_bad(const S& s1, const S& s2, const S& s3, const S& s4) {
  unsigned r1 = pick(s1);
  unsigned r2 = pick(s2);
  unsigned r3 = pick(s3);
  unsigned r4 = pick(s4);
  int* p = nullptr;
  return *p;
}

// the two sides of the test need DIFFERENT inputs to be valid: when the selected input is null the
// callee returns normally, so the error is not reached on every side and stays latent here...
volatile int observed;
int safe_cell;

int* select_after_check(const S& s, const int* a, const int* b) {
  const int* q = s.rank > 100 ? a : b;
  if (!q) {
    return &safe_cell;
  }
  observed = *q;
  return nullptr;
}

int deref_after_checking_selected_input_ok(const S& s, const int* a, const int* b) {
  int* p = select_after_check(s, a, b);
  return *p;
}

// ...a caller whose selected input is null is safe, one whose selected input is present is not
int null_selected_input_high_ok() {
  S s{200};
  return deref_after_checking_selected_input_ok(s, nullptr, &safe_cell);
}

int null_selected_input_low_ok() {
  S s{5};
  return deref_after_checking_selected_input_ok(s, &safe_cell, nullptr);
}

int present_selected_input_high_bad() {
  S s{200};
  return deref_after_checking_selected_input_ok(s, &safe_cell, nullptr);
}

// two members spelled alike in two bases: the tests are on different members, so they are not
// complementary and the error stays latent here...
struct Left {
  unsigned rank;
};
struct Right {
  unsigned rank;
};
struct Both : Left, Right {};

bool left_is_high(const Both& b) { return b.Left::rank > 100; }
bool right_is_low(const Both& b) { return b.Right::rank <= 100; }
bool choose();

int members_of_two_bases_ok(const Both& b) {
  bool trigger;
  if (choose()) {
    trigger = left_is_high(b);
  } else {
    trigger = right_is_low(b);
  }
  if (!trigger) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

// ...a caller safe on both sides stays silent, the others report
int members_of_two_bases_safe_caller_ok() {
  Both b;
  b.Left::rank = 5;
  b.Right::rank = 200;
  return members_of_two_bases_ok(b);
}

int members_of_two_bases_left_caller_bad() {
  Both b;
  b.Left::rank = 200;
  b.Right::rank = 200;
  return members_of_two_bases_ok(b);
}

int members_of_two_bases_right_caller_bad() {
  Both b;
  b.Left::rank = 5;
  b.Right::rank = 5;
  return members_of_two_bases_ok(b);
}

// an unknown selector picks which callee tests the field, so the error needs the selector to agree
// with the callee: a selector that picks the high test for a small rank and the low test for a
// large one is safe. The selector is a test of this function on a value the precondition does not
// reach, so no condition shows it, and the two paths took different branches of it: they do not
// pair up, and the error stays latent here...
bool select_high();
bool is_high(const S& s) { return s.rank > 100; }
bool is_low(const S& s) { return s.rank <= 100; }

int selected_test_ok(const S& s) {
  bool trigger = select_high() ? is_high(s) : is_low(s);
  if (trigger) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// ...while a path that makes both calls, whatever they answer, reaches the error on every outcome
int both_selected_tests_bad(const S& s) {
  bool high = is_high(s);
  bool low = is_low(s);
  int* p = nullptr;
  return *p;
}

} // namespace latent_on_every_side_of_callee_split

#if __cplusplus >= 201703L
namespace latent_on_every_side_of_callee_split {

// Pulse does not report an empty optional's access in a lambda: the origin stays unreported, and
// the caller keeps its own report
int optional_in_lambda_caller_bad() {
  auto f = [](const S& s) {
    unsigned rank = pick(s);
    std::optional<int> o;
    return *o;
  };
  return f(S{5});
}

} // namespace latent_on_every_side_of_callee_split
#endif
