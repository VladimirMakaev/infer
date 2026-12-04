/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The clang frontend captures a procedure it has no body for as a declaration: its signature,
// no body. parity.sil is the same program in Textual, where not_defined_here has a body with an
// error, so --capture-textual captures it as a declaration too.

int not_defined_here(int x, int* p);

int calls_declared_bad() {
  int* q = 0;
  not_defined_here(1, q);
  return *q;
}

int good_bad() {
  int* q = 0;
  return *q;
}
