/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <unordered_map>
#include <vector>

// Symbolic keys in hash maps; see also FP_lookup_after_insert_ok (std::map,
// constant key) and FP_find_after_push_back_ok in std_containers.cpp.
namespace map_lookup_after_insert {

// the hash map model does not record the inserted key, so find() can miss it
int FP_find_after_emplace_symbolic_key_ok(int key) {
  std::unordered_map<int, int> map;
  map.emplace(key, 1);
  auto it = map.find(key);
  const int* value = it == map.end() ? nullptr : &it->second;
  return *value;
}

struct Edge {
  int parent;
  int child;
  bool active;
};

// every child in the adjacency vector has an entry: neither model knows it
unsigned FP_paired_adjacency_and_nested_map_ok(const std::vector<Edge>& edges,
                                               int parent) {
  std::unordered_map<int, std::vector<int>> children;
  std::unordered_map<int, std::unordered_map<int, int>> weights;
  for (const Edge& edge : edges) {
    if (edge.active) {
      children[edge.parent].push_back(edge.child);
      weights[edge.parent].emplace(edge.child, 1);
    }
  }
  auto lookup = [&](int child) -> const int* {
    auto entry = weights.find(parent);
    if (entry == weights.end()) {
      return nullptr;
    }
    auto weight = entry->second.find(child);
    return weight == entry->second.end() ? nullptr : &weight->second;
  };
  unsigned sum = 0;
  auto direct = children.find(parent);
  if (direct != children.end()) {
    for (int child : direct->second) {
      sum += *lookup(child);
    }
  }
  return sum;
}

int find_arbitrary_key_bad(const std::unordered_map<int, int>& map, int key) {
  auto it = map.find(key);
  const int* value = it == map.end() ? nullptr : &it->second;
  return *value;
}

int find_other_key_after_emplace_bad(int key) {
  std::unordered_map<int, int> map;
  map.emplace(key, 1);
  auto it = map.find(key ^ 1);
  const int* value = it == map.end() ? nullptr : &it->second;
  return *value;
}

int explicit_null_after_emplace_bad(int key) {
  std::unordered_map<int, int> map;
  map.emplace(key, 1);
  const int* value = nullptr;
  return *value;
}

} // namespace map_lookup_after_insert
