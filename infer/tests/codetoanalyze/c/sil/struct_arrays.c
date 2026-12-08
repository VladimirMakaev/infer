/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

struct pair {
  int first;
  int second;
};

struct bag {
  struct pair items[4];
};

long element_distance(void) {
  struct pair a[10];
  char* x = (char*)&a[5];
  char* y = (char*)&a[4];
  return x - y;
}

int rows(struct bag* b) {
  struct pair m[2][3];
  m[1][2] = b->items[3];
  return m[1][2].first;
}

unsigned long size_of_row(struct pair (*p)[3]) { return sizeof(*p); }
