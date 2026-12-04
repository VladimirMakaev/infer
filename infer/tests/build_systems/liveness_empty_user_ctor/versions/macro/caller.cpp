/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "item.h"
// The scalar is an unrelated dead store: it is lost when the procedure is not analyzed again.
void unused_item(int n) {
  Item item;
  int scaled = n * 3;
}
int unused_scalar(int n) {
  int scaled = n * 2;
  return 0;
}

EXTRA_PROCEDURE
