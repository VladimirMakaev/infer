/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "weak_definitions.h"

// strong definitions, in a file whose name is shorter than weak_definitions_longer_name.cpp's

int weak_zero_strong_one() { return 1; }

int inline_zero_strong_one() { return 1; }

int WeakOrStrong::method_weak_zero_strong_one() { return 1; }

template <>
int specialized_weak_zero_strong_one<int>() {
  return 1;
}
