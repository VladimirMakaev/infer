/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Each procedure allocates with malloc(sizeof(T)); the Textual round trip must report exactly what
// the native capture reports.

#include <stdlib.h>

struct item {
  int value;
  int extra[4];
};

int malloc_sizeof_struct_null_bad() {
  struct item* p = malloc(sizeof(struct item));
  return p->value;
}

int malloc_sizeof_struct_ok() {
  struct item* p = malloc(sizeof(struct item));
  if (p == NULL) {
    return 0;
  }
  p->value = 1;
  int v = p->value;
  free(p);
  return v;
}

void malloc_sizeof_int_leak_bad() {
  int* p = malloc(sizeof(int));
  if (p != NULL) {
    *p = 1;
  }
}

void malloc_sizeof_array_ok(int n) {
  int* p = malloc(n * sizeof(int));
  free(p);
}
