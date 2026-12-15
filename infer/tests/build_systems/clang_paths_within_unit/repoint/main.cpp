/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// ALIAS links to elsewhere.h, then to this file from the MARKER declaration on
#line 1 ALIAS
int repoint_before_ok() { return 1; }
#line 1 MARKER
int repoint_marker_ok() { return 0; }
#line 10 ALIAS
// in this file now, so translated with it
int repoint_changed_bad() {
  int* p = nullptr;
  return *p;
}
#line 30 UNIT
int repoint_control_bad() {
  int* p = nullptr;
  return *p;
}

int repoint_control_ok() { return 0; }
