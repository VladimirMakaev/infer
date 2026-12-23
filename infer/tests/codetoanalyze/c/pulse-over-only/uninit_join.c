/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

struct cell {
  float x;
  float y;
};

float read_x(struct cell* c) { return c->x; }

// each branch reports the unwritten field, which has the name of its declaration on both
// branches; the join keeps that name and must not fail, and the read after it and the null
// dereference after that are still reported
void branch_reports_then_join_bad(int cond) {
  struct cell c;
  float r;
  if (cond) {
    r = read_x(&c);
  } else {
    r = read_x(&c) + 1;
  }
  r = r + read_x(&c);
  int* p = 0;
  *p = (int)r;
}

void same_name_on_both_branches_bad(int cond) {
  struct cell c;
  float r = read_x(&c);
  if (cond) {
    r = r + 1;
  }
  r = r + read_x(&c);
  int* p = 0;
  *p = (int)r;
}
