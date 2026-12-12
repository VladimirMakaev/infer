/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A callee tests an element of an array that its caller filled: the caller knows the element, so
// the outcome of the test is known in the caller too.

namespace array_element_condition {

struct Item {
  int key;
  int value;
};

int* find_first(int* a, int k) {
  if (a[0] == k) {
    return a;
  }
  return nullptr;
}

Item* find_item(Item* items, int k) {
  if (items[0].key == k) {
    return &items[0];
  }
  return nullptr;
}

int* find_second(int* a, int k) {
  if (a[1] == k) {
    return &a[1];
  }
  return nullptr;
}

// the looked-up key differs from the stored one on every execution

void next_key_bad(int k) {
  int a[1];
  a[0] = k;
  *find_first(a, k + 1) = 1;
}

void struct_next_key_bad(int k) {
  Item items[1];
  items[0].key = k;
  items[0].value = 0;
  find_item(items, k + 1)->value = 1;
}

void second_next_key_bad(int k) {
  int a[2];
  a[0] = k + 1;
  a[1] = k;
  *find_second(a, k + 1) = 1;
}

void constant_other_key_bad() {
  int a[1];
  a[0] = 3;
  *find_first(a, 4) = 1;
}

// the looked-up key is the stored one

void same_key_ok(int k) {
  int a[1];
  a[0] = k;
  *find_first(a, k) = 1;
}

void struct_same_key_ok(int k) {
  Item items[1];
  items[0].key = k;
  items[0].value = 0;
  find_item(items, k)->value = 1;
}

void second_same_key_ok(int k) {
  int a[2];
  a[0] = k + 1;
  a[1] = k;
  *find_second(a, k) = 1;
}

// the caller does not know the element: the issue depends on its value

void unknown_element_latent(int* a, int k) { *find_first(a, k) = 1; }

} // namespace array_element_condition
