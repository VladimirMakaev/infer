/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A local constant whose every reference is a read by constant evaluation is
// marked is_only_read_by_constant_evaluation.

template <int N>
int tag() {
  return N;
}

int f(int x) {
  const int asserted = 1; // marked
  static_assert(asserted == 1, "");
  const int bound = 2; // marked
  int a[bound] = {0};
  const int argument = 3; // marked
  const int label = 4; // marked
  const int base = 5; // marked
  enum { Value = base + 1 };
  const int sized = 6; // not marked: sizeof does not read
  const int unchosen = 7; // not marked: the operand is not evaluated
  enum { Other = __builtin_choose_expr(1, 1, unchosen + 1) };
  const int runtime = 8; // not marked: read at run time
  int mutable_local = 9; // not marked: not a constant
  static_assert(sizeof(mutable_local) == sizeof(int), "");
  const int right = 10; // marked: the left operand does not short-circuit
  static_assert(sizeof(int) > 0 && right == 10, "");
  const int dependent = 11; // not marked: the template is not resolved
  auto lambda = [](auto t) { decltype(t)::template apply<dependent>(); };
  (void)lambda;
  switch (x) {
  case label:
    return a[0] + tag<argument>() + Value + Other + runtime;
  default:
    return static_cast<int>(sizeof(sized));
  }
}
