/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <array>

namespace std_array_lookup {

struct Slot {
  int key;
  int value;
};

std::array<Slot, 4> global_table;

Slot* find_global(int key) {
  for (auto& slot : global_table) {
    if (slot.key == key) {
      return &slot;
    }
  }
  return nullptr;
}

// whether the key is in the table depends on the table's contents, which are not known here
int global_table_lookup_ok(int key) { return find_global(key)->value; }

Slot* find_in(std::array<Slot, 2>& table, int key) {
  for (auto& slot : table) {
    if (slot.key == key) {
      return &slot;
    }
  }
  return nullptr;
}

// every key of the table is 0, so the lookup of 5 fails
int local_absent_key_bad() {
  std::array<Slot, 2> table{};
  return find_in(table, 5)->value;
}

// the first slot holds the key, so the lookup succeeds
int local_key_stored_ok() {
  std::array<Slot, 2> table{};
  table.begin()->key = 5;
  return find_in(table, 5)->value;
}

// every element of the table is null
int null_element_bad() {
  std::array<int*, 2> pointers{};
  return **pointers.begin();
}

} // namespace std_array_lookup
