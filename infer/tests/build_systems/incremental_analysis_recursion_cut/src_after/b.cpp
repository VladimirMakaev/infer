/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

int* a(int n);

int* b(int n, int unused) { return a(n); }

void deref_b_bad() { *b(0, 0) = 1; }

void b_not_null_ok() {
  if (b(0, 0) != nullptr) {
    int* p = nullptr;
    *p = 1;
  }
}

void control_bad() {
  int* p = nullptr;
  *p = 1;
}
