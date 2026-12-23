/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <functional>
#include <map>
#include <set>
#include <string>
#include <unordered_map>
#include <unordered_set>

namespace contains_find {

// null exactly when find() reaches end()
const int* lookup_or_null(const std::unordered_map<int, int>& map, int key) {
  auto it = map.find(key);
  if (it == map.end()) {
    return nullptr;
  }
  return &it->second;
}

// contains() on the same key says that find() does not reach end()
int contains_guards_lookup_ok(const std::unordered_map<int, int>& map,
                              int key) {
  return map.contains(key) ? *lookup_or_null(map, key) : 0;
}

int contains_guards_find_in_same_function_ok(
    const std::unordered_map<int, int>& map, int key) {
  if (!map.contains(key)) {
    return 0;
  }
  auto it = map.find(key);
  const int* value = it == map.end() ? nullptr : &it->second;
  return *value;
}

class Registry {
 public:
  bool has(int key) const { return entries_.contains(key); }

  const int* get(int key) const {
    auto it = entries_.find(key);
    if (it == entries_.end()) {
      return nullptr;
    }
    return &it->second;
  }

  void remove(int key) { entries_.erase(key); }

 private:
  std::unordered_map<int, int> entries_;
};

int registry_has_guards_get_ok(const Registry& registry, int key) {
  return registry.has(key) ? *registry.get(key) : -1;
}

const int* lookup_ordered(const std::map<int, int>& map, int key) {
  auto it = map.find(key);
  return it == map.end() ? nullptr : &it->second;
}

int ordered_map_contains_guards_lookup_ok(const std::map<int, int>& map,
                                          int key) {
  return map.contains(key) ? *lookup_ordered(map, key) : -1;
}

const int* find_element(const std::unordered_set<int>& set, int key) {
  auto it = set.find(key);
  return it == set.end() ? nullptr : &*it;
}

int set_contains_guards_find_ok(const std::unordered_set<int>& set, int key) {
  return set.contains(key) ? *find_element(set, key) : -1;
}

// nothing says that the key is there
int lookup_unguarded_bad(const std::unordered_map<int, int>& map, int key) {
  return *lookup_or_null(map, key);
}

int contains_other_key_bad(const std::unordered_map<int, int>& map,
                           int key,
                           int other) {
  return map.contains(other) ? *lookup_or_null(map, key) : 0;
}

int contains_other_map_bad(const std::unordered_map<int, int>& map,
                           const std::unordered_map<int, int>& other,
                           int key) {
  return other.contains(key) ? *lookup_or_null(map, key) : 0;
}

int not_contains_guards_lookup_bad(const std::unordered_map<int, int>& map,
                                   int key) {
  return map.contains(key) ? 0 : *lookup_or_null(map, key);
}

int key_changed_after_contains_bad(const std::unordered_map<int, int>& map,
                                   int key) {
  if (map.contains(key)) {
    key++;
    return *lookup_or_null(map, key);
  }
  return 0;
}

int remove_after_has_bad(Registry& registry, int key) {
  if (registry.has(key)) {
    registry.remove(key);
    return *registry.get(key);
  }
  return -1;
}

int clear_after_contains_bad(std::unordered_map<int, int>& map, int key) {
  if (map.contains(key)) {
    map.clear();
    return *lookup_or_null(map, key);
  }
  return 0;
}

void erase_found(std::unordered_map<int, int>& map, int key) {
  auto it = map.find(key);
  if (it != map.end()) {
    map.erase(it);
  }
}

int callee_erase_after_contains_bad(std::unordered_map<int, int>& map,
                                    int key) {
  if (map.contains(key)) {
    erase_found(map, key);
    return *lookup_or_null(map, key);
  }
  return 0;
}

// the iterator no longer names the element of the key after ++
int step_after_find_bad(const std::unordered_map<int, int>& map, int key) {
  if (!map.contains(key)) {
    return 0;
  }
  auto it = map.find(key);
  ++it;
  const int* value = it == map.end() ? nullptr : &it->second;
  return *value;
}

void advance(std::unordered_map<int, int>::iterator& it) { ++it; }

// nor when a callee steps it
int step_in_helper_bad(std::unordered_map<int, int>& map, int key) {
  if (!map.contains(key)) {
    return 0;
  }
  auto it = map.find(key);
  if (it == map.end()) {
    return 0;
  }
  advance(it);
  if (it == map.end()) {
    const int* result = nullptr;
    return *result;
  }
  return 0;
}

void replace_with_end(std::unordered_map<int, int>::iterator& it,
                      std::unordered_map<int, int>& map) {
  it = map.end();
}

// nor when a callee assigns it another iterator
int reassign_in_helper_bad(std::unordered_map<int, int>& map, int key) {
  if (!map.contains(key)) {
    return 0;
  }
  auto it = map.find(key);
  replace_with_end(it, map);
  if (it == map.end()) {
    const int* result = nullptr;
    return *result;
  }
  return 0;
}

// the key is there, the value it maps to is null
int present_key_null_value_bad(std::unordered_map<int, int*>& map, int key) {
  if (!map.contains(key)) {
    return 0;
  }
  auto it = map.find(key);
  if (it == map.end()) {
    return 0;
  }
  it->second = nullptr;
  return *it->second;
}

// only the standard comparisons of the key type are trusted: a custom,
// transparent comparator may order a key and an argument of another type
// differently
struct TransparentLess {
  using is_transparent = void;
  bool operator()(int a, int b) const { return a < b; }
  bool operator()(int a, long b) const { return static_cast<long>(a) - 1 < b; }
  bool operator()(long a, int b) const { return a < static_cast<long>(b) - 1; }
};

int heterogeneous_lookup_bad(const std::map<int, int, TransparentLess>& map) {
  if (map.contains(1) && map.find(1L) == map.end()) {
    const int* result = nullptr;
    return *result;
  }
  return 0;
}

// and several keys can be equivalent to an argument of another type
struct LookupRange {
  using is_transparent = void;
  bool operator()(int a, int b) const { return a < b; }
  bool operator()(int a, long b) const { return a < b; }
  bool operator()(long a, int b) const { return a < static_cast<long>(b) - 1; }
};

int heterogeneous_count_bad(const std::set<int, LookupRange>& set) {
  int present = set.contains(1L);
  int count = set.count(1L);
  if (present == 1 && count > present) {
    const int* result = nullptr;
    return *result;
  }
  return 0;
}

// an enumerator is an int to the analysis, but a transparent comparator can
// tell them apart
enum Choice : int { one = 1 };

struct EnumLess {
  using is_transparent = void;
  bool operator()(int a, int b) const { return a < b; }
  bool operator()(int a, Choice b) const { return a - 1 < static_cast<int>(b); }
  bool operator()(Choice a, int b) const { return static_cast<int>(a) < b - 1; }
};

int enum_lookup_bad(const std::map<int, int, EnumLess>& map) {
  if (map.contains(1) && map.find(one) == map.end()) {
    const int* result = nullptr;
    return *result;
  }
  return 0;
}

struct EnumRange {
  using is_transparent = void;
  bool operator()(int a, int b) const { return a < b; }
  bool operator()(int a, Choice b) const { return a < static_cast<int>(b); }
  bool operator()(Choice a, int b) const { return static_cast<int>(a) < b - 1; }
};

int enum_count_bad(const std::set<int, EnumRange>& set) {
  int present = set.contains(one);
  int count = set.count(one);
  if (present == 1 && count > present) {
    const int* result = nullptr;
    return *result;
  }
  return 0;
}

bool operator<(int a, Choice b) { return a - 1 < static_cast<int>(b); }
bool operator<(Choice a, int b) { return static_cast<int>(a) < b - 1; }

// std::less<> is transparent too
int std_transparent_less_bad(const std::map<int, int, std::less<>>& map) {
  if (map.contains(1) && map.find(one) == map.end()) {
    const int* result = nullptr;
    return *result;
  }
  return 0;
}

// a comparator that reads through a pointer key can change its result while
// the pointer stays the same
struct ComparePointee {
  bool operator()(const int* a, const int* b) const { return *a < *b; }
};

int pointee_comparator_bad(const std::set<const int*, ComparePointee>& set) {
  int score = 1;
  const int* key = &score;
  if (!set.contains(key)) {
    return 0;
  }
  score = 2;
  if (set.find(key) == set.end()) {
    const int* result = nullptr;
    return *result;
  }
  return 0;
}

// std::less compares pointers by address
const int* const* find_pointer(const std::set<const int*>& set,
                               const int* key) {
  auto it = set.find(key);
  return it == set.end() ? nullptr : &*it;
}

int pointer_key_contains_guards_find_ok(const std::set<const int*>& set,
                                        const int* key) {
  return set.contains(key) ? *find_pointer(set, key) == key : 0;
}

// std::erase_if can remove the key
int erase_if_after_contains_bad(std::map<int, int>& map, int key) {
  if (!map.contains(key)) {
    return 0;
  }
  std::erase_if(map, [key](const auto& entry) { return entry.first == key; });
  if (!map.contains(key)) {
    const int* result = nullptr;
    return *result;
  }
  return 0;
}

// so can a loop erasing through iterators, whether or not it reaches the key
int loop_erase_after_contains_bad(std::map<int, int>& map, int key) {
  if (!map.contains(key)) {
    return 0;
  }
  for (auto it = map.begin(); it != map.end();) {
    if (it->first == key) {
      it = map.erase(it);
    } else {
      ++it;
    }
  }
  if (!map.contains(key)) {
    const int* result = nullptr;
    return *result;
  }
  return 0;
}

void erase_key_in_loop(std::map<int, int>& map, int key) {
  for (auto it = map.cbegin(); it != map.cend();) {
    if (it->first == key) {
      it = map.erase(it);
    } else {
      ++it;
    }
  }
}

int callee_loop_erase_after_contains_bad(std::map<int, int>& map, int key) {
  if (!map.contains(key)) {
    return 0;
  }
  erase_key_in_loop(map, key);
  if (!map.contains(key)) {
    const int* result = nullptr;
    return *result;
  }
  return 0;
}

// wherever the iterators of the loop come from: taken before the lookup,
int cached_iterators_loop_erase_after_contains_bad(std::map<int, int>& map,
                                                   int key) {
  auto it = map.cbegin();
  auto last = map.cend();
  if (!map.contains(key)) {
    return 0;
  }
  while (it != last) {
    if (it->first == key) {
      it = map.erase(it);
    } else {
      ++it;
    }
  }
  if (!map.contains(key)) {
    const int* result = nullptr;
    return *result;
  }
  return 0;
}

// through a const view of the map,
int const_view_loop_erase_after_contains_bad(std::map<int, int>& map, int key) {
  const std::map<int, int>& view = map;
  if (!view.contains(key)) {
    return 0;
  }
  for (auto it = view.begin(); it != view.end();) {
    if (it->first == key) {
      it = map.erase(it);
    } else {
      ++it;
    }
  }
  if (!view.contains(key)) {
    const int* result = nullptr;
    return *result;
  }
  return 0;
}

std::map<int, int>::const_iterator first_of(const std::map<int, int>& map) {
  return map.begin();
}

std::map<int, int>::const_iterator end_of(const std::map<int, int>& map) {
  return map.end();
}

// or from callees
int const_getters_loop_erase_after_contains_bad(std::map<int, int>& map,
                                                int key) {
  if (!map.contains(key)) {
    return 0;
  }
  auto it = first_of(map);
  auto last = end_of(map);
  while (it != last) {
    if (it->first == key) {
      it = map.erase(it);
    } else {
      ++it;
    }
  }
  if (!map.contains(key)) {
    const int* result = nullptr;
    return *result;
  }
  return 0;
}

// merge() moves keys out of a map of another type
int merge_from_after_contains_bad(std::map<int, int>& source,
                                  std::map<int, int, std::greater<int>>& dest,
                                  int key) {
  if (!source.contains(key) || dest.contains(key)) {
    return 0;
  }
  dest.merge(source);
  if (!source.contains(key)) {
    const int* result = nullptr;
    return *result;
  }
  return 0;
}

// iterating a const container erases none of its keys
int const_iteration_between_lookups_ok(const std::map<int, int>& map, int key) {
  if (!map.contains(key)) {
    return 0;
  }
  int smallest = map.begin()->first;
  return smallest + *lookup_ordered(map, key);
}

// an iterator into a container that can change is taken to erase its keys
int FP_iteration_between_lookups_ok(std::map<int, int>& map, int key) {
  if (!map.contains(key)) {
    return 0;
  }
  int smallest = map.begin()->first;
  return smallest + *lookup_ordered(map, key);
}

const int* lookup_named(const std::unordered_map<std::string, int>& map,
                        const std::string& key) {
  auto it = map.find(key);
  return it == map.end() ? nullptr : &it->second;
}

// only scalar keys are related: the key object of a class type could change
// between the two calls without the value of its address changing
int FP_string_key_contains_guards_lookup_ok(
    const std::unordered_map<std::string, int>& map, const std::string& key) {
  return map.contains(key) ? *lookup_named(map, key) : -1;
}

} // namespace contains_find
