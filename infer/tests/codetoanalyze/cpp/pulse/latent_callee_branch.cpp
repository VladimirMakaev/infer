/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A callee that tests a field or a parameter splits the caller's state into one
// state per branch. When the caller then reaches the same error on every
// branch, the error does not depend on the callee's test and is reported.

#include <optional>

namespace latent_callee_branch {

bool unknown_condition();
int unknown_find(const char* s, char c);

int* null_if_unknown() {
  static int x;
  if (unknown_condition()) {
    return nullptr;
  }
  return &x;
}

struct LazyInit {
  bool initialized_ = false;
  int count_ = 0;

  void try_init() {
    if (initialized_) {
      return;
    }
    count_++;
  }

  bool is_set() const {
    if (initialized_) {
      return true;
    }
    return false;
  }

  int literal_null_after_field_test_bad() {
    try_init();
    int* p = nullptr;
    return *p;
  }

  int nullable_after_field_test_bad() {
    try_init();
    return *null_if_unknown();
  }

  int inline_field_test_bad() {
    if (!initialized_) {
      count_++;
    }
    return *null_if_unknown();
  }
};

int* null_if_initialized(LazyInit* l) {
  if (l->initialized_) {
    return nullptr;
  }
  return &l->count_;
}

// only the branch of the callee where the field is set returns null
int deref_null_if_initialized_latent(LazyInit* l) {
  return *null_if_initialized(l);
}

int set_initialized_then_deref_bad(LazyInit* l) {
  l->initialized_ = true;
  return *null_if_initialized(l);
}

static int above_three(int x) {
  if (x > 3) {
    return 1;
  }
  return 0;
}

int literal_null_after_parameter_test_bad(int x) {
  int r = above_three(x);
  int* p = nullptr;
  return *p + r;
}

// only the branch where x > 3 reaches the dereference
int literal_null_after_one_branch_latent(int x) {
  int* p = nullptr;
  if (above_three(x) == 1) {
    return *p;
  }
  return 0;
}

static int split_at(const char* s) {
  int i = unknown_find(s, '!');
  if (i >= 0) {
    return i + 1;
  }
  return 0;
}

// FN: each state names the result of the unknown call made in the callee with a value of its own,
// and two calls of an unknown function need not return the same value (see below)
int FN_literal_null_after_unknown_result_test_bad(const char* s) {
  int entry = split_at(s);
  int* p = nullptr;
  return *p + entry;
}

int mode;
int get_value(int x); // may read [mode]

static bool value_above_three(int x) { return get_value(x) > 3; }

// two calls of get_value with different values of mode: each test can fail
int unknown_results_of_two_calls_latent(int x, int choose) {
  if (choose == 17) {
    mode = 0;
    if (!value_above_three(x)) {
      return 0;
    }
  } else {
    mode = 10;
    if (value_above_three(x)) {
      return 0;
    }
  }
  int* p = nullptr;
  return *p;
}

// reached when x > 3 if the field is set, when x <= 3 if not: the test of the caller must agree
// with the test of the callee
int field_test_and_own_test_disagree_latent(LazyInit* l, int x) {
  int* p = nullptr;
  bool set = l->is_set();
  bool reach = (x > 3) ? set : !set;
  if (reach) {
    return *p;
  }
  return 0;
}

static int different_accesses(int x) {
  int* p = nullptr;
  if (above_three(x)) {
    return *p;
  }
  return 1 + *p;
}

// FN: one of two different dereferences of the callee happens whatever x, but each is latent on
// its own branch of the callee's test and they are not merged into one manifest report
int FN_call_different_accesses_bad(int x) { return different_accesses(x); }

static int deref_if_above_three(int x, int* p) {
  if (above_three(x)) {
    return *p;
  }
  return 0;
}

int call_with_valid_pointer_ok(int x) {
  int v = 0;
  return deref_if_above_three(x, &v);
}

int null_on_both_branches_bad(int x) {
  int* p;
  if (above_three(x)) {
    p = nullptr;
  } else {
    p = nullptr;
  }
  return *p;
}

static int* null_from_both_branches(int x) {
  if (above_three(x)) {
    return nullptr;
  }
  return nullptr;
}

int deref_null_from_both_branches_bad(int x) {
  return *null_from_both_branches(x);
}

// each branch of the callee's test reaches the dereference for a different value of y: whether it
// happens depends on the callee's test for every y
int different_guards_on_each_branch_latent(int x, int y) {
  if (above_three(x)) {
    if (y != 1) {
      return 0;
    }
  } else {
    if (y != 2) {
      return 0;
    }
  }
  int* p = nullptr;
  return *p;
}

int incompatible_ranges_on_each_branch_latent(int x, int y) {
  if (above_three(x)) {
    if (y >= 0) {
      return 0;
    }
  } else {
    if (y <= 0) {
      return 0;
    }
  }
  int* p = nullptr;
  return *p;
}

int call_different_guards_bad() { return different_guards_on_each_branch_latent(4, 1); }

int call_incompatible_ranges_bad() {
  return incompatible_ranges_on_each_branch_latent(4, -1);
}

// FN: for 0 < y < 4 both branches reach the dereference, but the states are combined only when
// they agree on the conditions of this procedure
int FN_compatible_ranges_on_each_branch_bad(int x, int y) {
  if (above_three(x)) {
    if (y <= 0) {
      return 0;
    }
  } else {
    if (y >= 4) {
      return 0;
    }
  }
  int* p = nullptr;
  return *p;
}

// the branches of the callee's test agree on the test of y
int same_guard_on_each_branch_bad(int x, int y) {
  int r = above_three(x);
  if (y != 1) {
    return 0;
  }
  int* p = nullptr;
  return *p + r;
}

int literal_null_after_two_tests_bad(LazyInit* l, int x) {
  l->try_init();
  int r = above_three(x);
  int* p = nullptr;
  return *p + r;
}

// the dereference is reached only when exactly one of x and y is above three
int literal_null_after_one_of_two_tests_latent(int x, int y) {
  int* p = nullptr;
  if (above_three(x) + above_three(y) == 1) {
    return *p;
  }
  return 0;
}

// the latent error of the callee happens on both branches of the field test
int call_latent_callee_after_field_test_bad(LazyInit* l) {
  l->try_init();
  return literal_null_after_one_branch_latent(5);
}

// still latent: whether the error of the callee happens depends on x
int call_latent_callee_with_parameter_after_field_test_ok(LazyInit* l, int x) {
  l->try_init();
  return literal_null_after_one_branch_latent(x);
}

// the error of the callee is reported in the callee
int call_callee_with_error_ok(LazyInit* l) {
  return l->literal_null_after_field_test_bad();
}

// std::optional needs C++17 (cpp/pulse-11 recompiles this file under -std=c++11)
#if __cplusplus >= 201703L
int empty_optional_after_parameter_test_bad(int x) {
  int r = above_three(x);
  std::optional<int> o;
  return o.value() + r;
}

// empty optional accesses are not reported in lambdas: the error of the lambda stays latent so
// that its caller reports it
int call_lambda_with_empty_optional_bad() {
  auto f = [](int x) {
    int r = above_three(x);
    std::optional<int> o;
    return o.value() + r;
  };
  return f(5);
}
#endif

} // namespace latent_callee_branch
