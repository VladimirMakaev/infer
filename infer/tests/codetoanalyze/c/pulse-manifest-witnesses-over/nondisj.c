/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// With one disjunct, the second path goes to the non-disjunctive state, whose execution finds the
// null dereference and reports it without stopping: no disjunct is an error for it, so the summary
// keeps a witness, flagged non-disjunctive.
void nondisj_null_bad(int a, int k) {
  int x = 0;
  if (a) {
    x = 1;
  } else {
    x = 2;
  }
  if (x == 2) {
    int* p = 0;
    *p = k;
  }
}

// the null dereference is on every path: its error disjunct is kept, and no witness
void all_paths_null_bad(int a, int k) {
  int x = 0;
  if (a) {
    x = 1;
  }
  int* p = 0;
  *p = k + x;
}
