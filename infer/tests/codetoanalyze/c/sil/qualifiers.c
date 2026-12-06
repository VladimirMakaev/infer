/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// volatile and restrict are written before each type they qualify: a
// declaration's own type, a pointee, an array element, and the types of loads,
// stores and casts

struct with_qualified_fields {
  volatile int count;
  int* restrict data;
  volatile int* pointee;
};

int read_through(volatile int* p) { return *p; }

void write_through(volatile int* p, int v) { *p = v; }

int volatile_local(int x) {
  volatile int v = x;
  return v;
}

void copy(int* restrict dst, int* restrict src, int n) {
  for (int i = 0; i < n; i++) {
    dst[i] = src[i];
  }
}

int* volatile* to_volatile_pointer(int* volatile* pp) { return pp; }

int volatile_array(void) {
  volatile int a[3] = {1, 2, 3};
  return a[1];
}

int cast_to_volatile(int* p) { return *(volatile int*)p; }

int read_field(struct with_qualified_fields* s) { return s->count + *s->pointee; }
