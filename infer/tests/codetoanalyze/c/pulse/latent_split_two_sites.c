/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdlib.h>

static int is_zero(int key) {
  if (key == 0) {
    return 1;
  }
  return 0;
}

// each side of the split reads the freed cell at its own line: two accesses,
// each reached for one value of [key] only, so neither is reported here
static int read_freed(int key, int* p) {
  free(p);
  if (is_zero(key)) {
    return *p;
  }
  return *p;
}

int read_freed_wrapper(int key, int* p) { return read_freed(key, p); }

// each caller reaches one of the two accesses, through its own branch
void read_freed_zero_bad() {
  int* p = (int*)malloc(sizeof(int));
  if (p) {
    read_freed_wrapper(0, p);
  }
}

void read_freed_nonzero_bad() {
  int* p = (int*)malloc(sizeof(int));
  if (p) {
    read_freed_wrapper(1, p);
  }
}
