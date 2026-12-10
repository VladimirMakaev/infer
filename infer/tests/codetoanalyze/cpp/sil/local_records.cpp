/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Same-named local classes of one function, dumped and parsed back: the second S is S_0, and its
// method is S_0.get.
int local_records() {
  struct S {
    int a;
    int get() { return a; }
  };
  S s1{1};
  int r = s1.get();
  {
    struct S {
      long b;
      int get() { return (int)b; }
    };
    S s2{2};
    r += s2.get();
  }
  return r;
}
