/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// alias.c is the source of ALIAS until the MARKER declaration removes it, then this file is
#line 1 ALIAS
int sibling_before_ok() { return 1; }
#line 1 MARKER
int sibling_marker_ok() { return 0; }
#line 10 ALIAS
// the header of this file now, so translated with it
int sibling_changed_bad() {
  int* p = nullptr;
  return *p;
}
#line 30 UNIT
int sibling_control_bad() {
  int* p = nullptr;
  return *p;
}

int sibling_control_ok() { return 0; }
