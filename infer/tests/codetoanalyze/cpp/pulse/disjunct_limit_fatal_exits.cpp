/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <vector>

// Disjuncts that ended in a fatal exit must not take the place of the ones that still have code
// to run when the disjunct limit is reached.
namespace disjunct_limit_fatal_exits {

[[noreturn]] void fatal_error(const char* message);

// Shaped like a format-string checker: one path returns and every error path ends in a
// [[noreturn]] call, so its summary has one path that continues and twelve fatal exits. The exits
// depend on the argument, so callers that pass their own parameters keep them apart.
void check_spec(int spec) {
  if (spec == 1) fatal_error("1");
  if (spec == 2) fatal_error("2");
  if (spec == 3) fatal_error("3");
  if (spec == 4) fatal_error("4");
  if (spec == 5) fatal_error("5");
  if (spec == 6) fatal_error("6");
  if (spec == 7) fatal_error("7");
  if (spec == 8) fatal_error("8");
  if (spec == 9) fatal_error("9");
  if (spec == 10) fatal_error("10");
  if (spec == 11) fatal_error("11");
  if (spec == 12) fatal_error("12");
}

void check_not_null(int* p) {
  if (p == nullptr) fatal_error("null");
}

int* null_or_valid(int x) {
  static int value;
  return x ? &value : nullptr;
}

// one call leaves room under the limit: reported before and after
void deref_after_one_check_bad(int a) {
  check_spec(a);
  int* p = nullptr;
  *p = 42;
}

// 1 + 12 + 12 disjuncts after the second call: the fatal exits used to take every slot, and
// nothing after the calls was analysed
void deref_after_two_checks_bad(int a, int b) {
  check_spec(a);
  check_spec(b);
  int* p = nullptr;
  *p = 42;
}

void deref_after_three_checks_bad(int a, int b, int c) {
  check_spec(a);
  check_spec(b);
  check_spec(c);
  int* p = nullptr;
  *p = 42;
}

int copy_after_two_checks_bad(const std::vector<int>& source, int a, int b) {
  auto copy = source; // only read below
  check_spec(a);
  check_spec(b);
  return copy[0];
}

int copy_modified_after_two_checks_ok(const std::vector<int>& source, int a, int b) {
  auto copy = source;
  check_spec(a);
  check_spec(b);
  copy.push_back(1);
  return copy[0];
}

// the null case of [p] survives the two checks...
void deref_maybe_null_after_two_checks_bad(int x, int a, int b) {
  int* p = null_or_valid(x);
  check_spec(a);
  check_spec(b);
  *p = 42;
}

// ...and a fatal exit that gives way at the limit still ends its path: the null case stops in
// [check_not_null] and never reaches the dereference
void deref_checked_after_two_checks_ok(int x, int a, int b) {
  int* p = null_or_valid(x);
  check_spec(a);
  check_spec(b);
  check_not_null(p);
  *p = 42;
}

} // namespace disjunct_limit_fatal_exits
