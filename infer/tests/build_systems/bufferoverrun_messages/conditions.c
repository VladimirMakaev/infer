/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

int unknown(void);

/* the else branch is never taken */
int condition_always_true_bad(void) {
  int x = 3;
  if (x > 2) {
    return unknown();
  } else {
    return 0;
  }
}

/* the then branch is never taken */
int condition_always_false_bad(void) {
  int x = 3;
  if (x < 2) {
    return 0;
  } else {
    return unknown();
  }
}

int negated_condition_always_true_bad(void) {
  int x = 3;
  if (!(x < 2)) {
    return unknown();
  } else {
    return 0;
  }
}

int negated_condition_always_false_bad(void) {
  int x = 3;
  if (!(x > 2)) {
    return 0;
  } else {
    return unknown();
  }
}

int loop_condition_always_true_bad(void) {
  int i = 0;
  while (i >= 0) {
    if (unknown()) {
      return i;
    }
  }
  return -1;
}

int condition_unknown_ok(int x) {
  if (x > 2) {
    return unknown();
  } else {
    return 0;
  }
}
