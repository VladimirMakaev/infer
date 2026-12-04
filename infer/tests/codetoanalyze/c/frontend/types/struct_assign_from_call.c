/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

struct pair {
  unsigned a;
  unsigned b;
};

struct pair make_pair(void) {
  struct pair p = {1, 2};
  return p;
}

// copied field by field
void assign_plain(struct pair* p) { *p = make_pair(); }

unsigned assignment_value(struct pair* p) { return (*p = make_pair()).a; }

// whole-struct store, as before
void assign_volatile(volatile struct pair* p) { *p = make_pair(); }

// copied through the conversion to the atomic type, as before
void assign_atomic(_Atomic struct pair* p) { *p = make_pair(); }

struct sized {
  unsigned n;
  int tail[];
};

struct sized make_sized(void) {
  struct sized s = {2};
  return s;
}

void assign_flexible(struct sized* s) { *s = make_sized(); }

struct nested_sized {
  struct sized inner;
};

struct nested_sized make_nested_sized(void) {
  struct nested_sized s = {{2}};
  return s;
}

void assign_nested_flexible(struct nested_sized* s) { *s = make_nested_sized(); }

union sized_or_long {
  struct sized s;
  long l;
};

union sized_or_long make_sized_or_long(void) {
  union sized_or_long u = {.l = 2};
  return u;
}

void assign_union_flexible(union sized_or_long* u) { *u = make_sized_or_long(); }

// more scalars than an unrolled copy: whole-struct store
struct wide {
  int a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q;
};

struct wide make_wide(void) {
  struct wide w = {0};
  return w;
}

void assign_wide(struct wide* w) { *w = make_wide(); }
