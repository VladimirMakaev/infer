/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>

// A call whose callee summary has more paths than the disjunct limit allows is expanded for each
// path of the caller in order, and the first paths of the caller fill the budget. A later path of
// the caller that holds a null returned by an earlier call must keep one of its results, or the
// null is gone before it is dereferenced.

namespace disjunct_cap_null_witness {

struct Item {
  int value;
};

int coin(int k);

Item g_item;

int g_last_key;

// Sixteen key paths, each ending in a non-null item, an exit or a null item: more paths than the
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
  if (coin(key + 100)) {
    return &g_item;
  }
  if (coin(key + 200)) {
    abort();
  }
  return nullptr;
}

// The same, except that the second kind of path dereferences null instead of exiting.
Item* make_item_or_crash_bad() {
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
  if (coin(key + 100)) {
    return &g_item;
  }
  if (coin(key + 200)) {
    int* p = nullptr;
    *p = key;
  }
  return nullptr;
}

Item* make_null() { return nullptr; }

int one_item_bad() {
  Item* item = make_item();
  return item->value;
}

int third_of_four_items_bad() {
  Item* first = make_item();
  Item* second = make_item();
  Item* third = make_item();
  Item* fourth = make_item();
  return third->value;
}

int first_of_four_items_bad() {
  Item* first = make_item();
  Item* second = make_item();
  Item* third = make_item();
  Item* fourth = make_item();
  return first->value;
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

// Known false negatives. Every path holds a null in `held` from the start, so every kept result
// that continues holds a null too, and the only other kept results are exits, or errors in the
// second test. Exits, errors and exceptions are never replaced, so the path on which the third
// item is null is dropped as before.
int FN_held_third_of_four_items_bad() {
  Item* held = make_null();
  Item* first = make_item();
  Item* second = make_item();
  Item* third = make_item();
  Item* fourth = make_item();
  int value = third->value;
  return held == nullptr ? value : 0;
}

int FN_held_third_of_four_items_after_errors_bad() {
  Item* held = make_null();
  Item* first = make_item_or_crash_bad();
  Item* second = make_item_or_crash_bad();
  Item* third = make_item_or_crash_bad();
  Item* fourth = make_item_or_crash_bad();
  int value = third->value;
  return held == nullptr ? value : 0;
}

} // namespace disjunct_cap_null_witness
