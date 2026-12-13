/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "lib/skipped.h"

// The parameter names Visitor first: building Visitor's record translates its method, which names
// Leaf, and Leaf's base is Visitor again, whose record is still being built. Visitor's record must
// reach this file's type environment all the same (tenv.exp), next to Leaf's and LeafHolder's.

int visitor_value_init_key_zero_bad(Visitor& v) {
  LeafHolder* h = new LeafHolder();
  int* p = nullptr;
  int r = 0;
  if (h->leaf.key == 0) {
    r = *p; // key is zero-initialized
  }
  delete h;
  return r;
}

int visitor_value_init_key_nonzero_ok(Visitor& v) {
  LeafHolder* h = new LeafHolder();
  int* p = nullptr;
  int r = 0;
  if (h->leaf.key != 0) {
    r = *p;
  }
  delete h;
  return r;
}
