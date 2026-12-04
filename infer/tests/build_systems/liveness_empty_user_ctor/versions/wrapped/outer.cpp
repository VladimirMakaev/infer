/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "common.h"

// Wrapped is defined in leaf.cpp: an edit there must not drop these dead stores.
void outer_bad() {
  Wrapped wrapper;
  int control = 42;
}
