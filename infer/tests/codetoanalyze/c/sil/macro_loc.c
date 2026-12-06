/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// the statements a macro expands to keep the location of its expansion

#define CHECK_POSITIVE(x) \
  if ((x) <= 0) {         \
    return -1;            \
  }

#define TWICE(x) ((x) + (x))

int checked_double(int n) {
  CHECK_POSITIVE(n);
  return TWICE(n);
}
