/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

/* The first version of owner.c, which defines [moved] and [guard]; the second version,
   owner_moved.c, leaves them to destination.c. Their local variables make their stored attributes
   sort after those of the definitions that replace them. */

int* moved(void) {
  int l1 = 1, l2 = 2, l3 = 3, l4 = 4, l5 = 5, l6 = 6, l7 = 7, l8 = 8;
  return 0;
}

int guard(void) {
  int l1 = 1, l2 = 2, l3 = 3, l4 = 4, l5 = 5, l6 = 6, l7 = 7, l8 = 8;
  return 0;
}

/* the same in both versions: reported after each capture */
int control_bad(void) {
  int* p = 0;
  return *p;
}
