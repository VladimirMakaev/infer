/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "weak_definitions.h"

// weak definitions, in a file whose name is longer than strong.cpp's

__attribute__((weak)) int weak_zero_strong_one() { return 0; }

__attribute__((weak)) int WeakOrStrong::method_weak_zero_strong_one() { return 0; }

template <>
__attribute__((weak)) int specialized_weak_zero_strong_one<int>() {
  return 0;
}
