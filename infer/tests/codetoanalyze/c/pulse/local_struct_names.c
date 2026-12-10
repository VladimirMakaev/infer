/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

static int g_cell;

// A struct defined in the member list of another one belongs to the function: the inner S is a
// second S of the function, with its own fields, and copying it copies q.
int shadowing_member_struct_bad(void) {
  struct S {
    int* p;
  };
  {
    struct Outer {
      struct S {
        int* p;
        int* q;
      } member;
    };
    struct S x = {&g_cell, 0};
    struct S y = x;
    int r = *y.q;
    (void)r;
  }
  struct S a = {&g_cell};
  struct S b = a;
  return *b.p;
}

// A struct defined in an enumerator belongs to the function too.
int enum_shadow_struct_bad(void) {
  struct S {
    int* p;
  };
  {
    enum E { size = sizeof(struct S {
      int* p;
      int* q;
    }) };
    struct S x = {&g_cell, 0};
    struct S y = x;
    int r = *y.q;
    (void)r;
  }
  struct S a = {&g_cell};
  struct S b = a;
  return *b.p;
}

int enum_distinct_struct_bad(void) {
  struct S {
    int* p;
  };
  {
    enum E { size = sizeof(struct T {
      int* p;
      int* q;
    }) };
    struct T x = {&g_cell, 0};
    struct T y = x;
    int r = *y.q;
    (void)r;
  }
  struct S a = {&g_cell};
  struct S b = a;
  return *b.p;
}

// The S declared in the enumerator is the first S of the function, so the block's S is the
// later one, with its own fields.
int enum_first_struct_bad(void) {
  enum E { size = sizeof(struct S { int* p; }) };
  {
    struct S {
      int* p;
      int* q;
    };
    struct S x = {&g_cell, 0};
    struct S y = x;
    int r = *y.q;
    (void)r;
  }
  struct S a = {&g_cell};
  struct S b = a;
  return *b.p;
}

int enum_first_distinct_bad(void) {
  enum E { size = sizeof(struct S { int* p; }) };
  {
    struct T {
      int* p;
      int* q;
    };
    struct T x = {&g_cell, 0};
    struct T y = x;
    int r = *y.q;
    (void)r;
  }
  struct S a = {&g_cell};
  struct S b = a;
  return *b.p;
}

int distinct_member_struct_bad(void) {
  struct S {
    int* p;
  };
  {
    struct Outer {
      struct T {
        int* p;
        int* q;
      } member;
    };
    struct T x = {&g_cell, 0};
    struct T y = x;
    int r = *y.q;
    (void)r;
  }
  struct S a = {&g_cell};
  struct S b = a;
  return *b.p;
}
