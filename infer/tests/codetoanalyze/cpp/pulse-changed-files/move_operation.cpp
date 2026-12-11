/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "shared.h"

bool fails_here();

// Not in the changed files: analysed only because the copy in shared.h asks
// whether this move constructor copies. Its own null dereference must still be
// reported.
SharedValue::SharedValue(SharedValue&& other) : data(other.data) {
  if (fails_here()) {
    int* p = nullptr;
    *p = 1;
  }
}
