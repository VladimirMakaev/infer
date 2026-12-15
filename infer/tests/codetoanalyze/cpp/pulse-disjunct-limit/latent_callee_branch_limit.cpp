/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// With at most two disjuncts, a state that reaches the null dereference may be
// dropped. Only the states that are kept count to show that the dereference
// happens on every branch of a callee's test.

static int split(int x) {
  if (x > 3) {
    return 1;
  }
  return 0;
}

int literal_null_after_test_bad(int x) {
  int r = split(x);
  int* p = nullptr;
  return *p + r;
}

int early_return_latent(int gate, int x) {
  if (gate == 17) {
    return 7;
  }
  int r = split(x);
  int* p = nullptr;
  return *p + r;
}

int late_return_latent(int gate, int x) {
  if (gate == 17) {
    int r = split(x);
    int* p = nullptr;
    return *p + r;
  }
  return 7;
}

int only_one_branch_latent(int x) {
  if (!split(x)) {
    return 7;
  }
  int* p = nullptr;
  return *p;
}
