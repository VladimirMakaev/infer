/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

// the helpers of tu_local_valid.cpp
int* TuLocalVirtual::helper() {
  static int storage;
  return &storage;
}

int* TuLocalVirtualFlip::helper() { return nullptr; }
