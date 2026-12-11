/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

/* The fixed version of caller.c, captured in its place into the results of the first. */

void helper_one(int* p);
void helper_two(int* p);

/* the same in both versions: reported after each capture */
int control_bad(void) {
  int* p = 0;
  return *p;
}

/* no null dereference any more, and a call to helper_two instead of helper_one */
int caller(void) {
  int x = 0;
  helper_two(&x);
  return x;
}
