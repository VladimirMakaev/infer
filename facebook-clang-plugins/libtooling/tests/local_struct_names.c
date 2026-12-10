/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// C: a struct defined in the member list of another one belongs to the
// function, so the inner S is the function's S_0.
void local_structs(void) {
  struct S {
    int x;
  };
  {
    struct Outer {
      struct S {
        long y;
      } member;
    };
    struct S inner = {0};
    (void)inner.y;
  }
}

// A struct defined in an enumerator belongs to the function too: here it is
// the first S, and the block's S is S_0.
int enum_first(void) {
  enum E { v = sizeof(struct S { int x; }) };
  {
    struct S {
      long y;
    };
    struct S later = {0};
    (void)later;
  }
  struct S first = {0};
  return first.x + v;
}

// The S in the enumerator of the inner block is S_0.
int enum_later(void) {
  struct S {
    int x;
  };
  {
    enum E { v = sizeof(struct S { long y; }) };
    struct S later = {0};
    (void)later;
    return v;
  }
}

// A struct defined in the array bound of a field: S_0.
int inside_field(void) {
  struct S {
    int x;
  };
  {
    struct Outer {
      int a[sizeof(struct S { long y; })];
    };
    struct S later = {0};
    return (int)later.y;
  }
}
