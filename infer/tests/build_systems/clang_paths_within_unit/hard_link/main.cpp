/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// ALIAS links to outside/main.cpp, a hard link of this file, then to this file from the MARKER
// declaration on: the same file before and after, under another name
#line 1 ALIAS
int hard_link_before_ok() { return 1; }
#line 1 MARKER
int hard_link_marker_ok() { return 0; }
#line 10 ALIAS
// in this file now, so translated with it
int hard_link_changed_bad() {
  int* p = nullptr;
  return *p;
}
#line 30 UNIT
int hard_link_control_bad() {
  int* p = nullptr;
  return *p;
}

int hard_link_control_ok() { return 0; }
