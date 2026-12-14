/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The implicit copy and move operations of a union copy every member.
union U {
  int* p;
  struct {
    int a;
    int b;
  } s;
};

struct WithAnonymousUnion {
  int kind;
  union {
    int* p;
    long l;
  };
};

void copies(U& u, WithAnonymousUnion& w) {
  U copied = u;
  U moved = static_cast<U&&>(u);
  copied = u;
  moved = static_cast<U&&>(u);
  WithAnonymousUnion w_copied = w;
  w_copied = w;
}
