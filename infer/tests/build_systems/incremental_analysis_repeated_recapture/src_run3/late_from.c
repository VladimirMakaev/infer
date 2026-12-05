/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

int* late_null_source(void);

void deref_of_late_move_bad(void) {
  int* x = late_null_source();
  *x = 1;
}
