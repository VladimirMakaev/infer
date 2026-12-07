/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

struct Point {
  int x;
  int y;
};

struct WithArrays {
  int small[2];
  struct Point points[2];
  int matrix[2][2];
  int large[10];
  int empty[10][0];
};

struct ManyArrayElements {
  struct Point points[5];
  int matrix[2][2];
  int small[2];
  int k;
};

void copy_init(struct WithArrays* p) { struct WithArrays s = *p; }

void assign(struct WithArrays* p, struct WithArrays* q) { *p = *q; }

void copy_many_array_elements(struct ManyArrayElements* p) {
  struct ManyArrayElements s = *p;
}

struct Point make_point(int x, int y);

struct Point assign_from_call() {
  struct Point s;
  s = make_point(1, 2);
  return s;
}

struct Point assign_from_conditional(int c, struct Point* q) {
  struct Point s;
  s = c ? make_point(1, 2) : *q;
  return s;
}

struct Point* point_ptr();

void assign_call_through_call() { *point_ptr() = make_point(1, 2); }

void assign_stmt_expr_through_call(struct Point* q) {
  *point_ptr() = ({
    *q = make_point(1, 2);
    *q;
  });
}

struct Empty {};

struct Empty make_empty();

void assign_empty_through_pointer(struct Empty* p) { *p = make_empty(); }
