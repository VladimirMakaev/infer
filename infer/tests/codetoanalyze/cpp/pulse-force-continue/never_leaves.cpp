/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cassert>
#include <cstddef>
#include <vector>

void work();
bool done();

// no path leaves these, so nothing after a call to one of them runs

void spin_for() {
  for (;;) {
    work();
  }
}

void spin_while_true() {
  while (true) {
    work();
  }
}

void spin_do_while() {
  do {
    work();
  } while (1);
}

void spin_goto() {
again:
  work();
  goto again;
}

void call_spin_for_then_deref_null_ok() {
  spin_for();
  int* p = nullptr;
  *p = 42;
}

void call_spin_while_true_then_deref_null_ok() {
  spin_while_true();
  int* p = nullptr;
  *p = 42;
}

void call_spin_do_while_then_deref_null_ok() {
  spin_do_while();
  int* p = nullptr;
  *p = 42;
}

void call_spin_goto_then_deref_null_ok() {
  spin_goto();
  int* p = nullptr;
  *p = 42;
}

// every path is an assertion failure
void assert_unreachable() { assert(false); }

void call_assert_unreachable_then_deref_null_ok() {
  assert_unreachable();
  int* p = nullptr;
  *p = 42;
}

void deref_null_then_call_spin_for_bad() {
  int* p = nullptr;
  *p = 42;
  spin_for();
}

void call_spin_for_if_then_deref_null_bad(bool spin) {
  if (spin) {
    spin_for();
  }
  int* p = nullptr;
  *p = 42;
}

// an error inside the loop still reaches the summary, so callers see it
void check_then_deref_in_loop_bad(int* p) {
  for (;;) {
    if (p == nullptr) {
      *p = 42;
    }
    work();
  }
}

void call_check_then_deref_in_loop_with_null_bad() {
  check_then_deref_in_loop_bad(nullptr);
}

// more values than the default disjunct limit: some are dropped
int one_of_many(int x) {
  switch (x) {
    case 0:
      return 0;
    case 1:
      return 1;
    case 2:
      return 2;
    case 3:
      return 3;
    case 4:
      return 4;
    case 5:
      return 5;
    case 6:
      return 6;
    case 7:
      return 7;
    case 8:
      return 8;
    case 9:
      return 9;
    case 10:
      return 10;
    case 11:
      return 11;
    case 12:
      return 12;
    case 13:
      return 13;
    case 14:
      return 14;
    case 15:
      return 15;
    case 16:
      return 16;
    case 17:
      return 17;
    case 18:
      return 18;
    case 19:
      return 19;
    default:
      return 20;
  }
}

// a summary that dropped disjuncts is still treated as an unknown call
void spin_over_many_values(int x) {
  for (;;) {
    if (one_of_many(x) == 0) {
      work();
    }
  }
}

void FP_call_spin_over_many_values_then_deref_null_bad(int x) {
  spin_over_many_values(x);
  int* p = nullptr;
  *p = 42;
}

// these can leave, even where the analysis stops before it sees how, so the
// code after a call to one of them still runs

void count_to_100() {
  for (int i = 0; i < 100; i++) {
    work();
  }
}

void call_count_to_100_then_deref_null_bad() {
  count_to_100();
  int* p = nullptr;
  *p = 42;
}

void break_after_100_iterations() {
  for (int i = 0;; i++) {
    if (i == 100) {
      break;
    }
  }
}

void call_break_after_100_iterations_then_deref_null_bad() {
  break_after_100_iterations();
  int* p = nullptr;
  *p = 42;
}

int return_after_100_iterations() {
  for (int i = 0;; i++) {
    if (i == 100) {
      return i;
    }
  }
}

void call_return_after_100_iterations_then_deref_null_bad() {
  return_after_100_iterations();
  int* p = nullptr;
  *p = 42;
}

void spin_until_done() {
  while (true) {
    if (done()) {
      break;
    }
    work();
  }
}

void call_spin_until_done_then_deref_null_bad() {
  spin_until_done();
  int* p = nullptr;
  *p = 42;
}

void throw_after_100_iterations() {
  for (int i = 0;; i++) {
    if (i == 100) {
      throw i;
    }
  }
}

void catch_then_deref_null_bad() {
  try {
    throw_after_100_iterations();
  } catch (...) {
  }
  int* p = nullptr;
  *p = 42;
}

// the only way out is the exceptional edge from reserve() to the handler
void reserve_until_it_throws(std::vector<int>& v, size_t n) {
  for (;;) {
    try {
      v.reserve(n);
    } catch (...) {
      return;
    }
  }
}

void call_reserve_until_it_throws_then_deref_null_bad(std::vector<int>& v,
                                                      size_t n) {
  reserve_until_it_throws(v, n);
  int* p = nullptr;
  *p = 42;
}

int loop_until_computed_goto(bool stop) {
  void* target = stop ? &&out : &&again;
again:
  for (;;) {
    goto* target;
  }
out:
  return 0;
}

void call_loop_until_computed_goto_then_deref_null_bad(bool stop) {
  loop_until_computed_goto(stop);
  int* p = nullptr;
  *p = 42;
}

// the compiler must assume that an asm goto may jump to any label it lists
int loop_until_asm_goto() {
  for (;;) {
    asm goto("" : : : : out);
  }
out:
  return 0;
}

void call_loop_until_asm_goto_then_deref_null_bad() {
  loop_until_asm_goto();
  int* p = nullptr;
  *p = 42;
}
