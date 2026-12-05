/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

int* moved_null_source(void);

void deref_of_moved_definition_bad(void) {
  int* x = moved_null_source();
  *x = 1;
}
