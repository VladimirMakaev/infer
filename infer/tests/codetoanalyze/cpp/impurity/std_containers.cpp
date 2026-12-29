/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <list>
#include <map>

int map_iterate_pure(const std::map<int, int>& map) {
  int sum = 0;
  for (const auto& entry : map) {
    sum += entry.second;
  }
  return sum;
}

int map_find_pure(const std::map<int, int>& map) {
  auto it = map.find(1);
  return it == map.end() ? 0 : it->second;
}

void map_erase_impure(std::map<int, int>& map) { map.erase(map.begin()); }

// erasing a key from a map known to be empty changes nothing
void map_erase_key_if_empty_pure(std::map<int, int>& map) {
  if (map.empty()) {
    map.erase(7);
  }
}

void map_erase_key_if_not_empty_impure(std::map<int, int>& map) {
  if (!map.empty()) {
    map.erase(7);
  }
}

void list_write_elements_impure(std::list<int>& list) {
  for (auto& x : list) {
    x = 0;
  }
}

void map_write_found_impure(std::map<int, int>& map) {
  auto it = map.find(1);
  if (it != map.end()) {
    it->second = 2;
  }
}

// iterating a map that could be changed through the iterators changes nothing
int mutable_map_iterate_pure(std::map<int, int>& map) {
  int sum = 0;
  for (auto& entry : map) {
    sum += entry.second;
  }
  return sum;
}
