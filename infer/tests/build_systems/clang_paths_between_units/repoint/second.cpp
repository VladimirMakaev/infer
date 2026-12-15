/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// waits until alias.h links to this file, see capture_two_units.sh
#include "barrier"
#line 1 "alias.h"
// in this file now, so translated with it
int repoint_cached_bad() {
  int* p = nullptr;
  return *p;
}
#line 20 "second.cpp"
int repoint_control_bad() {
  int* p = nullptr;
  return *p;
}

int repoint_control_ok() { return 0; }
