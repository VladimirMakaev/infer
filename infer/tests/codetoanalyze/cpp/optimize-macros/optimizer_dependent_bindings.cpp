/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Built with -O2, where clang decides a __builtin_constant_p that it cannot
// fold on the AST only after inlining: 1 for the constants here, so the code
// that needs 0 is not compiled. Capture runs without optimization and cannot
// tell, so a reference bound after a branch on such a value is not checked,
// unlike one bound before any.

void consume(const int& value);
void effect();

static void bind_in_helper(const int* p) { consume(*p); }

void dead_binding_ok() {
  int x = 42;
  if (!__builtin_constant_p(x)) {
    const int* p = nullptr;
    consume(*p);
  }
}

void dead_binding_in_helper_ok() {
  int x = 42;
  if (!__builtin_constant_p(x)) {
    effect();
    bind_in_helper(nullptr);
  }
}

struct Base {
  int base;
};

struct Derived : virtual Base {
  int own;
};

void consume_base(const Base& base);

void dead_virtual_base_binding_ok() {
  int x = 42;
  if (!__builtin_constant_p(x)) {
    Derived* p = nullptr;
    consume_base(*p);
  }
}

static bool folds(int x) {
  if (__builtin_constant_p(x)) {
    return true;
  }
  return false;
}

void dead_binding_after_helper_branch_ok() {
  if (!folds(42)) {
    const int* p = nullptr;
    consume(*p);
  }
}

static void bind_unless(bool skip, const int* p) {
  if (!skip) {
    consume(*p);
  }
}

void dead_binding_in_helper_by_argument_ok() {
  int x = 42;
  bind_unless(__builtin_constant_p(x), nullptr);
}

// clang folds this one to 1, so the binding is compiled
void folded_binding_in_helper_bad() {
  if (__builtin_constant_p(42)) {
    bind_in_helper(nullptr);
  }
}

void binding_after_ignored_query_bad(int x) {
  (void)__builtin_constant_p(x);
  const int* p = nullptr;
  consume(*p);
}

// the branch may choose the pointer, so a binding after it is not checked
// either, also where the branch does not choose it
int g_value;

void pointer_chosen_by_query_ok() {
  const int* p = nullptr;
  int x = 42;
  if (__builtin_constant_p(x)) {
    p = &g_value;
  }
  consume(*p);
}

void FN_binding_after_branch_on_query_bad(int x) {
  if (__builtin_constant_p(x)) {
    effect();
  }
  const int* p = nullptr;
  consume(*p);
}

// false in code that runs, which is not constant evaluated
void constant_evaluation_branch_ok() {
  if (__builtin_is_constant_evaluated()) {
    const int* p = nullptr;
    consume(*p);
  }
}
