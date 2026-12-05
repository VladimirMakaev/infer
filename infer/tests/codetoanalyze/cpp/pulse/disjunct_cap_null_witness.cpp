/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>

// A call whose callee summary has more paths than the disjunct limit allows is expanded for each
// path of the caller in order, and the first paths of the caller fill the budget. A later path of
// the caller that holds a null returned by an earlier call is kept beside the budget, or the null
// is gone before it is dereferenced. The paths that fill the budget must stay as they are: the
// tests below that do not dereference an item are reported only through them.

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

// The same with an integer status: 1 for success, 0 for failure. A zero status is not a null
// pointer.
int make_status() {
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
    return 1;
  }
  if (coin(key + 200)) {
    abort();
  }
  return 0;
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

// Every path already holds a null in `held`, which does not hide the null third item.
int held_third_of_four_items_bad() {
  Item* held = make_null();
  Item* first = make_item();
  Item* second = make_item();
  Item* third = make_item();
  Item* fourth = make_item();
  int value = third->value;
  return held == nullptr ? value : 0;
}

// Only one path of the budget reaches the dereference: the three items are non-null and the last
// call took key 15.
int null_deref_after_four_items_bad() {
  Item* first = make_item();
  Item* second = make_item();
  Item* third = make_item();
  make_item();
  if (g_last_key == 15 && first && second && third) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int null_deref_after_four_statuses_bad() {
  int first = make_status();
  int second = make_status();
  int third = make_status();
  make_status();
  if (g_last_key == 15 && first && second && third) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int null_deref_after_four_items_in_loop_bad() {
  int sum = 0;
  for (int i = 0; i < 2; i++) {
    Item* first = make_item();
    Item* second = make_item();
    Item* third = make_item();
    make_item();
    if (g_last_key == 15 && first && second && third) {
      int* p = nullptr;
      sum += *p;
    }
  }
  return sum;
}

int g_int;

int* null_after_four_items() {
  Item* first = make_item();
  Item* second = make_item();
  Item* third = make_item();
  make_item();
  if (g_last_key == 15 && first && second && third) {
    return nullptr;
  }
  return &g_int;
}

int null_after_four_items_caller_bad() { return *null_after_four_items(); }

struct Holder {
  Item* ptr;
};

// Known false negative: only a null held by a local pointer itself is kept, not one stored in a
// member of a local object.
int FN_third_of_four_items_in_member_bad() {
  Item* first = make_item();
  Item* second = make_item();
  Holder holder;
  holder.ptr = make_item();
  Item* fourth = make_item();
  return holder.ptr->value;
}

} // namespace disjunct_cap_null_witness
