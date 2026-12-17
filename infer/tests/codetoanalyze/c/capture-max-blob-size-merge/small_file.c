/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Everything about this file fits under both limits: its issue is reported whatever happens to the
// other files.

void unaffected_null_dereference_bad(void) {
  int* p = 0;
  *p = 42;
}

void unaffected_ok(void) {
  int x = 42;
  int* p = &x;
  *p = 0;
}
