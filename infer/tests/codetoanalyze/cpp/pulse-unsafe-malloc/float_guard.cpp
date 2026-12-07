/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>

// the guard holds at run time, (int)(float)x being 16777216, so p is an allocation; realloc(p, 0)
// can still return null
void float_guard_before_realloc_bad() {
  int x = 16777217;
  int* p = nullptr;
  if ((int)(float)x != x) {
    p = (int*)malloc(sizeof(*p));
    if (!p) {
      return;
    }
  }
  int* q = (int*)realloc(p, 0);
  *q = 1;
  free(q);
}
