/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

/* The first version of caller.c, with a null dereference in caller: the test captures a copy of it,
   then a copy of caller_ok.c in its place. */

void helper_one(int* p);
void helper_two(int* p);

/* the same in both versions: reported after each capture */
int control_bad(void) {
  int* p = 0;
  return *p;
}

/* replaced by the second version, which has fewer local variables and calls another helper */
int caller(void) {
  int a = 1;
  int b = 2;
  int* p = 0;
  helper_one(&a);
  return *p + a + b;
}
