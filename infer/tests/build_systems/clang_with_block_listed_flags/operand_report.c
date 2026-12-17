/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Captured from `clang -I -DWRONG_MODE` with -I block listed: -DWRONG_MODE is the include
// directory there, not a macro, so only real_bug_bad must be reported.
#ifdef WRONG_MODE
int real_bug_bad(void) { return 0; }

int only_in_wrong_mode_ok(void) {
  int* p = 0;
  return *p;
}
#else
int real_bug_bad(void) {
  int* p = 0;
  return *p;
}

int only_in_wrong_mode_ok(void) { return 0; }
#endif
