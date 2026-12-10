/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

int use(int);

// a lambda in an unevaluated operand is never constructed, so the copy it
// names reads nothing and the store is still dead
int unevaluated_lambda_copy_bad(int a) {
  int x = a + 1;
  static int saved = use(sizeof([x]() { return x; }));
  return saved;
}
