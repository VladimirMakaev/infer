/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

int* null_source(void);

// The definition removed from removed_definition.c stays visible through the copy that an earlier
// capture stored, since a definition that moved to another file must stay visible too.
void FP_deref_of_removed_definition_ok(void) {
  int* x = null_source();
  *x = 2;
}
