/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

int emit();
struct Payload {
  int id = emit();
};
#include "both.h"
void on_value() { Value item; }
void on_plain() { Plain plain; }
int on_scalar(int n) {
  int scaled = n * 2;
  return 0;
}
