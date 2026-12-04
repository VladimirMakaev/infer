/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

using Payload = int;
#include "both.h"
void off_value() { Value item; }
void off_plain() { Plain plain; }
int off_scalar(int n) {
  int scaled = n * 2;
  return 0;
}
