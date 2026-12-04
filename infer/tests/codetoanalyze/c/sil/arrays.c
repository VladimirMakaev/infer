/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

struct flexible {
  int n;
  int data[];
};

struct zero_length {
  int n;
  int data[0];
};

struct grid {
  char name[16];
  int cells[2][3];
};

int sized(void) {
  int a[4];
  a[3] = 0;
  return a[3];
}

int nested(struct grid* g) { return g->cells[1][2] + g->name[15]; }

int members(struct flexible* f, struct zero_length* z) {
  return f->data[1] + z->data[1];
}
