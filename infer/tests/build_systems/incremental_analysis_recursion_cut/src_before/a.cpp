/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

int* b(int n, int unused);

// a and b form a recursion cycle; its analysis starts from a, so b's call to a
// is cut
int* a(int n) {
  if (n > 0) {
    return b(n - 1, 0);
  }
  return nullptr;
}
