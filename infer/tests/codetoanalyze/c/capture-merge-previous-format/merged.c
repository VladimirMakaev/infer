/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>

// reported only if the control merge carried this file's procedures into the merged capture
int merged_deref_bad() {
  int* p = NULL;
  return *p;
}

int merged_deref_ok() {
  int x = 0;
  int* p = &x;
  return *p;
}
