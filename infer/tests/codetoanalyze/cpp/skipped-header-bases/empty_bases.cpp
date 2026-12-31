/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "lib/skipped.h"

// The aggregate initializers name the empty bases before the member. With records for the bases
// they are lowered in place, and the member is stored into the object.

int two_tags_null_bad() {
  TwoTags t{{}, {}, nullptr};
  return *t.p;
}

int two_tags_ok() {
  int x = 1;
  TwoTags t{{}, {}, &x};
  return *t.p;
}

int ctor_tags_null_bad() {
  CtorTwoTags t{{}, {}, nullptr};
  return *t.p;
}
