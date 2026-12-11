/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

/* The second version of destination.c, which now defines [moved] and [guard] too. */

int* moved(void) { return 0; }
int guard(void) { return 0; }

/* [moved] returns null in both versions */
int caller_bad(void) { return *moved(); }

/* [guard] returns 0 in both versions, so the dereference is unreachable */
int caller_ok(void) {
  if (guard()) {
    int* p = 0;
    return *p;
  }
  return 0;
}
