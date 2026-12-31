/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "lib/collision.h"

// Initializing Wrapper and LayoutHolder lists the fields of their bases, Pair<FirstTag> and
// Layout<FirstTag>. That must not lay out Pair<SecondTag> and Layout<SecondTag>, which share the
// names of these bases.

int seed_pair_layout(int* p) {
  Wrapper wrap{{p, p}, 2};
  return wrap.extra;
}

int reordered_pair_ok() {
  int value = 17;
  Pair<SecondTag> pair{nullptr, &value};
  return *pair.selected;
}

int reordered_pair_bad() {
  int value = 17;
  Pair<SecondTag> pair{&value, nullptr};
  return *pair.selected;
}

int seed_layout(int i) {
  LayoutHolder holder{{i}, 2};
  return holder.other;
}

int null_pointer_of_other_layout_bad() {
  Layout<SecondTag> second{nullptr};
  return *second.pointer;
}
