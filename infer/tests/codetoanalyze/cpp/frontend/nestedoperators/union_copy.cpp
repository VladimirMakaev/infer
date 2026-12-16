/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The implicit copy and move operations of a union whose copy loads at most four
// values, none of which may hold an address, copy every member.
union U {
  int i;
  struct {
    short a;
    short b;
  } s;
};

struct WithAnonymousUnion {
  int kind;
  union {
    int i;
    float f;
  };
};

// A pointer may hold an address: the copy constructor copies nothing and the
// copy assignment is left undefined.
union WithPointer {
  int* p;
  unsigned bits;
};

// Five values: not copied either.
union Wide {
  float f;
  struct {
    int a;
    int b;
    int c;
    int d;
  } words;
};

// An array is loaded as a whole before its elements, even when they are empty:
// [rows] alone loads five values.
struct Empty {};

struct Empties {
  Empty values[4];
};

union EmptyRows {
  int i;
  Empties rows[4];
};

// Empty records load nothing, but the copy goes through at most sixteen fields
// and array elements: [tree] has thirty.
struct Empty1 {
  Empty left, right;
};

struct Empty2 {
  Empty1 left, right;
};

struct Empty3 {
  Empty2 left, right;
};

struct Empty4 {
  Empty3 left, right;
};

union EmptyTree {
  int i;
  Empty4 tree;
};

void copies(U& u,
            WithAnonymousUnion& w,
            WithPointer& p,
            Wide& wide,
            EmptyRows& rows,
            EmptyTree& tree) {
  U copied = u;
  U moved = static_cast<U&&>(u);
  copied = u;
  moved = static_cast<U&&>(u);
  WithAnonymousUnion w_copied = w;
  w_copied = w;
  WithPointer p_copied = p;
  p_copied = p;
  Wide wide_copied = wide;
  wide_copied = wide;
  EmptyRows rows_copied = rows;
  rows_copied = rows;
  EmptyTree tree_copied = tree;
  tree_copied = tree;
}
