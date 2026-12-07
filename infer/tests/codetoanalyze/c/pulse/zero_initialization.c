/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdlib.h>

// more fields than --clang-compound-literal-init-limit: a designated
// initializer of [struct outer] zero-initializes [inner] with one builtin call
struct big {
  int* p;
  int a;
  int b;
  int c;
  int d;
  float f;
};

struct outer {
  struct big inner;
  int* q;
};

int zeroed_pointer_field_bad() {
  struct outer o = {.q = NULL};
  return *o.inner.p;
}

int zeroed_int_field_ok() {
  struct outer o = {.q = NULL};
  if (o.inner.a != 0) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

int zeroed_int_field_bad() {
  struct outer o = {.q = NULL};
  if (o.inner.a == 0) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

int field_written_after_zeroing_ok() {
  int x = 0;
  struct outer o = {.q = NULL};
  o.inner.p = &x;
  return *o.inner.p;
}

int explicit_initializer_after_zeroing_bad() {
  int* p = malloc(sizeof(int));
  if (p == NULL) {
    return 0;
  }
  free(p);
  struct outer o = {.q = p};
  return *o.q;
}

int nonnull_field_overwritten_by_zeroed_literal_bad() {
  int x = 0;
  struct outer o = {.q = NULL};
  o.inner.p = &x;
  o = (struct outer){.q = &x};
  return *o.inner.p;
}

int zeroing_keeps_old_pointee_ok() {
  int x = 1;
  struct outer o = {.q = NULL};
  o.inner.p = &x;
  int* keep = o.inner.p;
  o = (struct outer){.q = NULL};
  if (x != 1) {
    int* p = NULL;
    return *p;
  }
  return *keep;
}

void zeroing_does_not_free_old_pointee_ok() {
  struct outer o = {.q = NULL};
  o.inner.p = malloc(sizeof(int));
  int* keep = o.inner.p;
  o = (struct outer){.q = NULL};
  free(keep);
}

union ptr_or_int {
  int* p;
  long v;
};

struct with_union {
  int* q;
  union ptr_or_int u;
  int a;
  int b;
  int c;
  int d;
};

struct outer_union {
  struct with_union w;
  int k;
};

// one cell per union member cannot see that writing [v] changed [p]
int union_member_written_through_sibling_ok() {
  int x = 0;
  struct outer_union o = {.k = 1};
  o.w.u.v = (long)&x;
  return *o.w.u.p;
}

int field_next_to_union_bad() {
  struct outer_union o = {.k = 1};
  return *o.w.q;
}

struct bits {
  unsigned flag : 1;
  unsigned kind : 3;
  int* p;
  int a;
  int b;
  int c;
};

struct outer_bits {
  struct bits b;
  int k;
};

int zeroed_bitfield_ok() {
  struct outer_bits o = {.k = 1};
  if (o.b.flag != 0 || o.b.kind != 0) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

// Array elements keep unknown contents: an element is also reached as
// [*(a + i)] or through a byte view, which are other cells, so a zero
// stored in [a[i]] would survive writes made that way.
struct with_array {
  int* ptrs[8];
  int* q;
  int a;
  int b;
  int c;
  int d;
};

struct outer_array {
  struct with_array w;
  int k;
};

int field_next_to_array_bad() {
  struct outer_array o = {.k = 1};
  return *o.w.q;
}

int FN_zeroed_struct_array_element_bad() {
  struct big a[2] = {{.a = 1}};
  return *a[1].p;
}

int pointer_add_ok(void) {
  int x = 42;
  int* a[16] = {0};
  *(a + 8) = &x;
  return *a[8];
}

int offset_store_bad(void) {
  int x = 42;
  int* a[16] = {0};
  int** before = &a[7];
  before[1] = &x;
  if (a[8] != 0) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

int byte_store_bad(void) {
  unsigned int a[16] = {0};
  ((unsigned char*)&a[8])[0] = 1;
  if (a[8] != 0) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

// the fields of a record of one scalar type are also reached by indexing
// the first one, which Pulse sees as other cells, so they are left unknown
struct dense {
  int a;
  int b;
  int c;
  int d;
  int e;
  int f;
};

struct outer_dense {
  struct dense d;
  int k;
};

int indexed_field_store_bad() {
  struct outer_dense o = {.k = 1};
  (&o.d.a)[1] = 1;
  if (o.d.b != 0) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

// the zero-length arrays are skipped without walking their element types
struct empty_0 {};
struct empty_1 {
  struct empty_0 a[0], b[0], c[0], d[0], e[0], f[0];
};
struct empty_2 {
  struct empty_1 a[0], b[0], c[0], d[0], e[0], f[0];
};
struct empty_3 {
  struct empty_2 a[0], b[0], c[0], d[0], e[0], f[0];
};
struct empty_4 {
  struct empty_3 a[0], b[0], c[0], d[0], e[0], f[0];
};
struct empty_5 {
  struct empty_4 a[0], b[0], c[0], d[0], e[0], f[0];
};
struct empty_6 {
  struct empty_5 a[0], b[0], c[0], d[0], e[0], f[0];
};
struct empty_7 {
  struct empty_6 a[0], b[0], c[0], d[0], e[0], f[0];
};
struct empty_8 {
  struct empty_7 a[0], b[0], c[0], d[0], e[0], f[0];
};
struct empty_9 {
  struct empty_8 a[0], b[0], c[0], d[0], e[0], f[0];
};

struct after_empty_arrays {
  struct empty_9 large;
  int* p;
  int a, b, c, d;
};

struct outer_after_empty_arrays {
  struct after_empty_arrays inner;
  int k;
};

int field_after_empty_arrays_bad() {
  struct outer_after_empty_arrays o = {.k = 1};
  return *o.inner.p;
}

// more cells than are written one by one: the contents stay unknown
struct five {
  int* p;
  int a;
  int b;
  int c;
  int d;
};

struct many_cells {
  struct five f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12;
  int* q;
};

struct outer_many_cells {
  struct many_cells inner;
  int k;
};

int FN_struct_of_66_cells_bad() {
  struct outer_many_cells o = {.k = 1};
  return *o.inner.q;
}

// a layout too big to walk, although it has few cells: unknown contents
struct empty {};
struct empties {
  struct empty a, b, c, d, e, f, g, h;
};

struct many_nodes {
  struct empties e0, e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13,
      e14, e15, e16, e17, e18, e19, e20, e21, e22, e23, e24, e25, e26, e27,
      e28, e29, e30, e31;
  int* p;
};

struct outer_many_nodes {
  struct many_nodes inner;
  int k;
};

int FN_layout_with_too_many_nodes_bad() {
  struct outer_many_nodes o = {.k = 1};
  return *o.inner.p;
}
