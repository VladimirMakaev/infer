/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>

// Known false negative. A call whose callee summary has more paths than the disjunct limit allows
// is expanded for every path of the caller, and the results are cut to the limit in order: the
// first paths of the caller fill the budget and the later ones are dropped. After four calls to a
// factory that may return null, the path on which the third result is null is gone before it is
// dereferenced. The FN_ row appears when the cut keeps room for the caller's later paths; the
// _bad control with a single call is reported today, and the _ok controls stay silent.

namespace disjunct_cap_at_calls {

struct Item {
  int value;
};

int coin(int k);

Item g_item;

Item* lookup(int key) {
  if (coin(key + 100)) {
    return nullptr;
  }
  return &g_item;
}

int g_last_key;

// Sixteen paths, each ending in a non-null item, a null item or an exit: more paths than the
// disjunct limit, and the first ones in the summary return a non-null item.
Item* make_item() {
  int key = 0;
  if (coin(1)) {
    key += 1;
  }
  if (coin(2)) {
    key += 2;
  }
  if (coin(3)) {
    key += 4;
  }
  if (coin(4)) {
    key += 8;
  }
  g_last_key = key;
  Item* item = lookup(key);
  if (item != nullptr) {
    return item;
  }
  if (coin(key + 200)) {
    abort();
  }
  return nullptr;
}

// The same, except that a missing item ends the program instead of being returned.
Item* make_item_or_exit() {
  int key = 0;
  if (coin(1)) {
    key += 1;
  }
  if (coin(2)) {
    key += 2;
  }
  if (coin(3)) {
    key += 4;
  }
  if (coin(4)) {
    key += 8;
  }
  g_last_key = key;
  Item* item = lookup(key);
  if (item == nullptr) {
    abort();
  }
  return item;
}

int one_item_bad() {
  Item* item = make_item();
  return item->value;
}

// Each call expands every path of the caller into the whole summary of the factory, which fills
// the disjunct budget. The paths of the caller that come after the first one must still be kept,
// or the null third item is dropped before it is dereferenced. That path is kept now, but it is
// reported only as latent: the factory compares the address of a global with null, so every path
// through a non-null item has the precondition that this address is not null.
int FN_third_of_four_items_bad() {
  Item* first = make_item();
  Item* second = make_item();
  Item* third = make_item();
  Item* fourth = make_item();
  return third->value;
}

int third_of_four_items_checked_ok() {
  Item* first = make_item();
  Item* second = make_item();
  Item* third = make_item();
  Item* fourth = make_item();
  if (third == nullptr) {
    return 0;
  }
  return third->value;
}

int third_of_four_items_or_exit_ok() {
  Item* first = make_item_or_exit();
  Item* second = make_item_or_exit();
  Item* third = make_item_or_exit();
  Item* fourth = make_item_or_exit();
  return third->value;
}

} // namespace disjunct_cap_at_calls
