/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <type_traits>

namespace constant_evaluation_query {

// at run time the query is false, so the compile-time branch never runs

void compile_time_branch_ok() {
  int* p = nullptr;
  if (std::is_constant_evaluated()) {
    *p = 1;
  }
}

void run_time_branch_bad() {
  int* p = nullptr;
  if (!std::is_constant_evaluated()) {
    *p = 1;
  }
}

void builtin_compile_time_branch_ok() {
  int* p = nullptr;
  if (__builtin_is_constant_evaluated()) {
    *p = 1;
  }
}

void builtin_run_time_branch_bad() {
  int* p = nullptr;
  if (!__builtin_is_constant_evaluated()) {
    *p = 1;
  }
}

// helpers with a separate compile-time implementation, called at run time

constexpr int* null_at_compile_time(int* p) {
  if (std::is_constant_evaluated()) {
    return nullptr;
  }
  return p;
}

constexpr int* null_at_run_time(int* p) {
  if (std::is_constant_evaluated()) {
    return p;
  }
  return nullptr;
}

void run_time_call_ok() {
  int x = 0;
  *null_at_compile_time(&x) = 1;
}

void run_time_call_bad() {
  int x = 0;
  *null_at_run_time(&x) = 1;
}

// the arguments of an immediate invocation are evaluated by the compiler: the query is true

struct answer {
  bool value;
};

consteval answer make_answer(bool value) { return {value}; }

void immediate_argument_bad() {
  answer a = make_answer(std::is_constant_evaluated());
  int* p = nullptr;
  if (a.value) {
    *p = 1;
  }
}

void immediate_argument_ok() {
  answer a = make_answer(std::is_constant_evaluated());
  int* p = nullptr;
  if (!a.value) {
    *p = 1;
  }
}

// An assertion checked only during constant evaluation, as in a standard library built without
// run-time assertions. It cannot fail at run time, so its exits must not crowd out the null return
// of the first load.

[[noreturn]] void report_error(const char* message);
bool has_extension(const char* path, const char* extension);
const char* source_path();
const char* destination_path();
int next_index();

constexpr int checked_index(int i, int n) {
  if (std::is_constant_evaluated() && (i < 0 || i >= n)) {
    report_error("index out of range");
  }
  return i;
}

int g_value;

int* load_entries(const char* path) {
  if (has_extension(path, ".a")) {
    g_value = checked_index(next_index(), 8) + checked_index(next_index(), 8);
    return &g_value;
  }
  return nullptr;
}

int* deref_after_two_entry_loads_bad() {
  int* src = load_entries(source_path());
  int* dst = load_entries(destination_path());
  *src = 1;
  return dst;
}

// one load stays under the disjunct limit either way
int* deref_after_one_entry_load_bad() {
  int* src = load_entries(source_path());
  *src = 1;
  return src;
}

// Limitations: the query in a callee answers as at run time, even when the compiler evaluates the
// call, and the initializer of a constant-initialized variable is analysed as run-time code, as
// the branches of [if consteval] are.

constexpr bool evaluated_by_compiler() { return std::is_constant_evaluated(); }

void FN_constexpr_initializer_bad() {
  constexpr bool flag = evaluated_by_compiler();
  int* p = nullptr;
  if (flag) {
    *p = 1;
  }
}

void FP_constexpr_initializer_ok() {
  constexpr bool flag = evaluated_by_compiler();
  int* p = nullptr;
  if (!flag) {
    *p = 1;
  }
}

// a const integral variable with a constant initializer is constant-initialized

void FN_const_initializer_bad() {
  const bool flag = std::is_constant_evaluated();
  int* p = nullptr;
  if (flag) {
    *p = 1;
  }
}

void FP_const_initializer_ok() {
  const bool flag = std::is_constant_evaluated();
  int* p = nullptr;
  if (!flag) {
    *p = 1;
  }
}

struct answers {
  bool direct;
  bool through_helper;
};

consteval answers make_answers(bool direct, bool through_helper) {
  return {direct, through_helper};
}

// the helper called in an immediate argument is evaluated by the compiler too: both are true
void FN_immediate_argument_through_helper_bad() {
  answers a = make_answers(std::is_constant_evaluated(), evaluated_by_compiler());
  int* p = nullptr;
  if (a.direct && a.through_helper) {
    *p = 1;
  }
}

void FP_immediate_argument_through_helper_ok() {
  answers a = make_answers(std::is_constant_evaluated(), evaluated_by_compiler());
  int* p = nullptr;
  if (a.direct && !a.through_helper) {
    *p = 1;
  }
}

// the same helper called at run time is false

void run_time_helper_call_bad() {
  int* p = nullptr;
  if (!evaluated_by_compiler()) {
    *p = 1;
  }
}

void run_time_helper_call_ok() {
  int* p = nullptr;
  if (evaluated_by_compiler()) {
    *p = 1;
  }
}

// the body of a consteval function is always evaluated by the compiler
consteval answer answer_from_body() { return {std::is_constant_evaluated()}; }

void FN_consteval_body_bad() {
  answer a = answer_from_body();
  int* p = nullptr;
  if (a.value) {
    *p = 1;
  }
}

void FP_consteval_body_ok() {
  answer a = answer_from_body();
  int* p = nullptr;
  if (!a.value) {
    *p = 1;
  }
}

} // namespace constant_evaluation_query
