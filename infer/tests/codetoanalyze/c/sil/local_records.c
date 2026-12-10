/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Same-named structs of one function, dumped and parsed back: the second S is S_1, because a
// struct really named S_0 is declared too.
int local_records(void) {
  struct S {
    int a;
  };
  struct S s1 = {1};
  int r = s1.a;
  {
    struct S_0 {
      char value;
    };
    struct S_0 taken = {2};
    r += taken.value;
  }
  {
    struct S {
      long b;
    };
    struct S s2 = {3};
    r += (int)s2.b;
  }
  return r;
}
