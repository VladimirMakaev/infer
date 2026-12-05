/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

int* null_source(void);

void FP_deref_of_removed_definition_ok(void) {
  int* x = null_source();
  *x = 1;
}
