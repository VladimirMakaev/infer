/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// waits until alias.c is removed, see capture_two_units.sh
#include "barrier"
#line 1 "alias.h"
// alias.h is now the header of this file, so translated with it
int sibling_cached_bad() {
  int* p = nullptr;
  return *p;
}
#line 20 "alias.cpp"
int sibling_control_bad() {
  int* p = nullptr;
  return *p;
}

int sibling_control_ok() { return 0; }
