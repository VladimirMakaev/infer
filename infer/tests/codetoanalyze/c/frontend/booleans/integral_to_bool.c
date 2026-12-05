/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

int integral_to_bool(int n, int x) {
  _Bool constant = 16;
  _Bool zero = 0;
  _Bool size = sizeof(int);
  _Bool variable = n;
  _Bool conditional = x ? 16 : 2;
  _Bool comparison = n < x;
  if (n) {
    return constant + zero + size + variable + conditional + comparison;
  }
  return 0;
}
