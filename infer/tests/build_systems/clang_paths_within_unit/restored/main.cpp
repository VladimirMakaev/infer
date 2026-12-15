/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// ALIAS links to this file, except while infer resolves it the first time: then it links to
// outside/elsewhere.h, and back to this file before that resolution returns
#line 1 ALIAS
int restored_first_ok() { return 1; }
#line 10 ALIAS
// in this file again, so translated with it
int restored_changed_bad() {
  int* p = nullptr;
  return *p;
}
#line 30 UNIT
int restored_control_bad() {
  int* p = nullptr;
  return *p;
}

int restored_control_ok() { return 0; }
