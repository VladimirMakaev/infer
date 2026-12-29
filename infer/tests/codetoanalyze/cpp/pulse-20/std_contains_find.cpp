/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <functional>
#include <map>
#include <new>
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

// nor does taking an iterator into a container that can change
int iteration_between_lookups_ok(std::map<int, int>& map, int key) {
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

void opaque(int);
void opaque_const_erase(const std::map<int, int>& map, int key);
void opaque_global_erase(int key);
extern std::map<int, int> global_map;

// an unknown callee can change the keys of what its arguments reach, even
// through a const reference
int opaque_const_erase_after_contains_bad(std::map<int, int>& map, int key) {
  const std::map<int, int>& view = map;
  if (!view.contains(key)) {
    return 0;
  }
  opaque_const_erase(view, key);
  if (!view.contains(key)) {
    const int* result = nullptr;
    return *result;
  }
  return 0;
}

// and of the globals
int opaque_global_erase_after_contains_bad(int key) {
  if (!global_map.contains(key)) {
    return 0;
  }
  opaque_global_erase(key);
  if (!global_map.contains(key)) {
    const int* result = nullptr;
    return *result;
  }
  return 0;
}

// so can a callee that calls one
void wrap_global_erase(int key) { opaque_global_erase(key); }

int wrapped_global_erase_after_contains_bad(int key) {
  if (!global_map.contains(key)) {
    return 0;
  }
  wrap_global_erase(key);
  if (!global_map.contains(key)) {
    const int* result = nullptr;
    return *result;
  }
  return 0;
}

// on one branch only
int conditional_opaque_const_erase_bad(std::map<int, int>& map,
                                       int key,
                                       bool erase) {
  if (!map.contains(key)) {
    return 0;
  }
  if (erase) {
    opaque_const_erase(map, key);
  }
  if (!map.contains(key)) {
    const int* result = nullptr;
    return *result;
  }
  return 0;
}

// but not of a map it is not given
int opaque_call_on_branch_ok(const std::map<int, int>& map, int key, int x) {
  if (!map.contains(key)) {
    return 0;
  }
  if (x > 0) {
    opaque(x);
  }
  return *lookup_ordered(map, key);
}

// a predicate that the model of erase_if does not run can erase through its
// capture
int predicate_erases_captured_map_bad(std::map<int, int>& map,
                                      std::map<int, int>& other,
                                      int key) {
  if (&map == &other || !map.contains(key)) {
    return 0;
  }
  std::erase_if(other, [&map, key](const auto& entry) {
    map.erase(key);
    return entry.first == key;
  });
  if (!map.contains(key)) {
    const int* result = nullptr;
    return *result;
  }
  return 0;
}

// two references can name the same map
int aliased_references_erase_bad(std::map<int, int>& map,
                                 std::map<int, int>& other,
                                 int key) {
  if (!map.contains(key)) {
    return 0;
  }
  other.erase(key);
  if (!map.contains(key)) {
    const int* result = nullptr;
    return *result;
  }
  return 0;
}

int aliased_conditional_erase_bad(std::map<int, int>& map,
                                  std::map<int, int>& other,
                                  int key,
                                  bool erase) {
  if (!map.contains(key)) {
    return 0;
  }
  if (erase) {
    other.erase(key);
  }
  if (!map.contains(key)) {
    const int* result = nullptr;
    return *result;
  }
  return 0;
}

// unless the program checks that they do not
int distinct_conditional_erase_ok(std::map<int, int>& map,
                                  std::map<int, int>& other,
                                  int key,
                                  bool erase) {
  if (&map == &other || !map.contains(key)) {
    return 0;
  }
  if (erase) {
    other.erase(key);
  }
  return *lookup_ordered(map, key);
}

// a change of the keys on one branch ends the relation where the branches
// meet, even when it erases another key: keys are not told apart
int FP_conditional_other_key_erase_ok(std::map<int, int>& map,
                                      int key,
                                      bool erase) {
  if (!map.contains(key)) {
    return 0;
  }
  if (erase) {
    map.erase(key + 1);
  }
  return *lookup_ordered(map, key);
}

// a change before the lookups leaves them related
int dominating_insert_then_branch_ok(std::map<int, int>& map, int key, int x) {
  map.emplace(key + 1, 0);
  if (!map.contains(key)) {
    return 0;
  }
  if (x > 0) {
    opaque(x);
  }
  return *lookup_ordered(map, key);
}

// and so does a loop that changes another, local map
int other_local_loop_erase_ok(const std::map<int, int>& map, int key) {
  std::map<int, int> temp;
  temp.emplace(key, 1);
  if (!map.contains(key)) {
    return 0;
  }
  for (auto it = temp.begin(); it != temp.end();) {
    it = temp.erase(it);
  }
  return *lookup_ordered(map, key);
}

static bool has_key(const std::map<int, int>& map, int key) {
  return map.contains(key);
}

static int bump(int x) { return x + 1; }

// a callee that changes no keys leaves the lookups related
int helper_contains_guards_lookup_ok(const std::map<int, int>& map, int key) {
  return has_key(map, key) ? *lookup_ordered(map, key) : -1;
}

int pure_call_on_branch_ok(const std::map<int, int>& map, int key, int x) {
  if (!map.contains(key)) {
    return 0;
  }
  if (x == 3) {
    x = bump(x);
  }
  return x + *lookup_ordered(map, key);
}

class Table {
 public:
  void forget(int key) { entries_.erase(key); }

  int size() const { return static_cast<int>(entries_.size()); }

  const int* get(int key) const {
    auto it = entries_.find(key);
    return it == entries_.end() ? nullptr : &it->second;
  }

  // a member function that changes the keys of the member map
  int forget_after_contains_bad(int key) {
    if (!entries_.contains(key)) {
      return 0;
    }
    forget(key);
    return *get(key);
  }

  // and one that only reads it
  int size_between_lookups_ok(int key) {
    if (!entries_.contains(key)) {
      return 0;
    }
    int n = size();
    return n + *get(key);
  }

 private:
  std::unordered_map<int, int> entries_;
};

// a change through a pointer that the loop assigns still ends the relation
// where the loop starts again, also on the path that skips the loop
int loop_local_alias_bad(std::unordered_map<int, int>& map, int key, int n) {
  if (!map.contains(key)) {
    return 0;
  }
  for (int i = 0; i < n; ++i) {
    std::unordered_map<int, int>* alias = &map;
    alias->erase(key);
  }
  return *lookup_or_null(map, key);
}

int loop_outer_alias_bad(std::unordered_map<int, int>& map, int key, int n) {
  std::unordered_map<int, int>* alias = &map;
  if (!map.contains(key)) {
    return 0;
  }
  for (int i = 0; i < n; ++i) {
    alias->erase(key);
  }
  return *lookup_or_null(map, key);
}

// the pointer names another map where the loop starts
int loop_reassigned_alias_bad(std::unordered_map<int, int>& map,
                              std::unordered_map<int, int>& other,
                              int key,
                              int n) {
  if (&map == &other || !map.contains(key)) {
    return 0;
  }
  std::unordered_map<int, int>* alias = &other;
  for (int i = 0; i < n; ++i) {
    alias = &map;
    alias->erase(key);
  }
  return *lookup_or_null(map, key);
}

int conditional_local_alias_bad(std::unordered_map<int, int>& map,
                                int key,
                                bool erase) {
  if (!map.contains(key)) {
    return 0;
  }
  if (erase) {
    std::unordered_map<int, int>* alias = &map;
    alias->erase(key);
  }
  return *lookup_or_null(map, key);
}

struct MapBox {
  std::unordered_map<int, int>* map;
};

MapBox* box_identity(MapBox* box) { return box; }

void erase_in_box(MapBox* box, int key) { box->map->erase(key); }

// a callee given a pointer that another call returned
int loop_box_result_bad(std::unordered_map<int, int>& map, int key, int n) {
  MapBox box{&map};
  if (!map.contains(key)) {
    return 0;
  }
  for (int i = 0; i < n; ++i) {
    erase_in_box(box_identity(&box), key);
  }
  return *lookup_or_null(map, key);
}

int conditional_box_result_bad(std::unordered_map<int, int>& map,
                               int key,
                               bool erase) {
  MapBox box{&map};
  if (!map.contains(key)) {
    return 0;
  }
  if (erase) {
    erase_in_box(box_identity(&box), key);
  }
  return *lookup_or_null(map, key);
}

int loop_direct_box_bad(std::unordered_map<int, int>& map, int key, int n) {
  MapBox box{&map};
  if (!map.contains(key)) {
    return 0;
  }
  for (int i = 0; i < n; ++i) {
    erase_in_box(&box, key);
  }
  return *lookup_or_null(map, key);
}

void erase_through(std::unordered_map<int, int>** pointer, int key) {
  (*pointer)->erase(key);
}

int pointer_to_pointer_erase_bad(std::unordered_map<int, int>& map, int key) {
  if (!map.contains(key)) {
    return 0;
  }
  std::unordered_map<int, int>* pointer = &map;
  erase_through(&pointer, key);
  return *lookup_or_null(map, key);
}

void retain(std::unordered_map<int, int>* map);
void erase_retained(int key);

// opaque code given a map can keep it and change it in a later call that is
// not given it
int escaped_opaque_erase_bad(std::unordered_map<int, int>& map, int key) {
  retain(&map);
  if (!map.contains(key)) {
    return 0;
  }
  erase_retained(key);
  return *lookup_or_null(map, key);
}

int escaped_conditional_erase_bad(std::unordered_map<int, int>& map,
                                  int key,
                                  bool erase) {
  retain(&map);
  if (!map.contains(key)) {
    return 0;
  }
  if (erase) {
    erase_retained(key);
  }
  return *lookup_or_null(map, key);
}

std::unordered_map<int, int>* retained_map;

void retain_known(std::unordered_map<int, int>* map) { retained_map = map; }

void erase_retained_known(int key) { retained_map->erase(key); }

int escaped_known_erase_bad(std::unordered_map<int, int>& map, int key) {
  retain_known(&map);
  if (!map.contains(key)) {
    return 0;
  }
  erase_retained_known(key);
  return *lookup_or_null(map, key);
}

// a callback that a standard algorithm runs can change the keys through its
// capture
int callback_loop_erase_bad(std::unordered_map<int, int>& map, int key, int n) {
  int values[] = {0};
  if (!map.contains(key)) {
    return 0;
  }
  for (int i = 0; i < n; ++i) {
    std::for_each(values, values + 1, [&](int) { map.erase(key); });
  }
  return *lookup_or_null(map, key);
}

int callback_conditional_erase_bad(std::unordered_map<int, int>& map,
                                   int key,
                                   bool run) {
  int values[] = {0};
  if (!map.contains(key)) {
    return 0;
  }
  if (run) {
    std::for_each(values, values + 1, [&](int) { map.erase(key); });
  }
  return *lookup_or_null(map, key);
}

// but not one that only reads
int callback_conditional_read_ok(std::unordered_map<int, int>& map,
                                 int key,
                                 bool run) {
  int values[] = {0};
  int sum = 0;
  if (!map.contains(key)) {
    return 0;
  }
  if (run) {
    std::for_each(values, values + 1, [&](int value) { sum += value; });
  }
  return sum + *lookup_or_null(map, key);
}

// a subscript of a key known to be there inserts nothing
int subscript_present_key_ok(std::unordered_map<int, int>& map, int key) {
  if (!map.contains(key)) {
    return 0;
  }
  map[key] = 1;
  return *lookup_or_null(map, key);
}

// a subscript of another key may insert it, which ends the relation as keys
// are not told apart
int FP_subscript_other_key_ok(std::unordered_map<int, int>& map, int key) {
  if (!map.contains(key)) {
    return 0;
  }
  map[key + 1] = 1;
  return *lookup_or_null(map, key);
}

void erase_in_first(std::unordered_map<int, int>& first,
                    std::unordered_map<int, int>& second,
                    int key) {
  first.erase(key);
}

// a callee that may change keys ends the relation of every map it is given,
// not only of the map it changes
int FP_callee_changes_other_map_ok(std::unordered_map<int, int>& map,
                                   std::unordered_map<int, int>& other,
                                   int key) {
  if (&map == &other || !map.contains(key)) {
    return 0;
  }
  erase_in_first(other, map, key);
  return *lookup_or_null(map, key);
}

struct MapHolder {
  std::unordered_map<int, int>* map;
};

// a branch that points a member at the tested map and erases through it
int reassigned_member_bad(MapHolder& holder,
                          std::unordered_map<int, int>& map,
                          int key,
                          bool erase) {
  if (holder.map == &map || !map.contains(key)) {
    return 0;
  }
  if (erase) {
    holder.map = &map;
    holder.map->erase(key);
  }
  return *lookup_or_null(map, key);
}

int reassigned_member_inline_lookup_bad(MapHolder& holder,
                                        std::unordered_map<int, int>& map,
                                        int key,
                                        bool erase) {
  if (holder.map == &map || !map.contains(key)) {
    return 0;
  }
  if (erase) {
    holder.map = &map;
    holder.map->erase(key);
  }
  auto it = map.find(key);
  const int* value = it == map.end() ? nullptr : &it->second;
  return *value;
}

int restored_member_bad(MapHolder& holder,
                        std::unordered_map<int, int>& map,
                        int key,
                        bool erase) {
  if (holder.map == &map || !map.contains(key)) {
    return 0;
  }
  if (erase) {
    std::unordered_map<int, int>* old = holder.map;
    holder.map = &map;
    holder.map->erase(key);
    holder.map = old;
  }
  return *lookup_or_null(map, key);
}

int loop_reassigned_member_bad(MapHolder& holder,
                               std::unordered_map<int, int>& map,
                               int key,
                               int n) {
  if (holder.map == &map || !map.contains(key)) {
    return 0;
  }
  for (int i = 0; i < n; ++i) {
    holder.map = &map;
    holder.map->erase(key);
  }
  return *lookup_or_null(map, key);
}

int same_member_erase_bad(MapHolder& holder, int key, bool erase) {
  if (!holder.map->contains(key)) {
    return 0;
  }
  if (erase) {
    holder.map->erase(key);
  }
  return *lookup_or_null(*holder.map, key);
}

void retain_const(const std::unordered_map<int, int>* map);

// opaque code can keep a map given through a const pointer, cast the const
// away and change it in a later call
int escaped_const_erase_bad(std::unordered_map<int, int>& map, int key) {
  retain_const(&map);
  if (!map.contains(key)) {
    return 0;
  }
  erase_retained(key);
  return *lookup_or_null(map, key);
}

std::unordered_map<int, int> shared_index;

void erase_in_shared_index(int key) { shared_index.erase(key); }

// a callee that changes a global map changes the map of the caller that is
// that global
int maybe_global_erase_bad(std::unordered_map<int, int>& map,
                           int key,
                           bool erase) {
  if (!map.contains(key)) {
    return 0;
  }
  if (erase) {
    erase_in_shared_index(key);
  }
  return *lookup_or_null(map, key);
}

int direct_global_erase_bad(int key, bool erase) {
  if (!shared_index.contains(key)) {
    return 0;
  }
  if (erase) {
    erase_in_shared_index(key);
  }
  return *lookup_or_null(shared_index, key);
}

// but not a local map, which no global can be
int local_map_global_erase_ok(int key, bool erase) {
  std::unordered_map<int, int> local;
  local[key] = 1;
  if (!local.contains(key)) {
    return 0;
  }
  if (erase) {
    erase_in_shared_index(key);
  }
  return *lookup_or_null(local, key);
}

struct EraseCallbackBase {
  std::unordered_map<int, int>* map;
  int key;
  void operator()(int) const { map->erase(key); }
};

struct EraseCallback : EraseCallbackBase {};

// a callback whose call operator is inherited
int inherited_callback_erase_bad(std::unordered_map<int, int>& map,
                                 int key,
                                 bool run) {
  int values[] = {0};
  if (!map.contains(key)) {
    return 0;
  }
  if (run) {
    std::for_each(values, values + 1, EraseCallback{{&map, key}});
  }
  return *lookup_or_null(map, key);
}

int own_callback_erase_bad(std::unordered_map<int, int>& map,
                           int key,
                           bool run) {
  int values[] = {0};
  if (!map.contains(key)) {
    return 0;
  }
  if (run) {
    std::for_each(values, values + 1, EraseCallbackBase{&map, key});
  }
  return *lookup_or_null(map, key);
}

struct ErasingOperand {
  std::unordered_map<int, int>* map;
  int key;
  friend bool operator<(const ErasingOperand& left, const ErasingOperand&) {
    left.map->erase(left.key);
    return false;
  }
};

// a standard comparator calls the operator of the class it compares
int class_less_erase_bad(std::unordered_map<int, int>& map,
                         int key,
                         bool compare) {
  if (!map.contains(key)) {
    return 0;
  }
  if (compare) {
    (void)std::max(ErasingOperand{&map, key},
                   ErasingOperand{&map, key},
                   std::less<ErasingOperand>{});
  }
  return *lookup_or_null(map, key);
}

int transparent_less_erase_bad(std::unordered_map<int, int>& map,
                               int key,
                               bool compare) {
  if (!map.contains(key)) {
    return 0;
  }
  if (compare) {
    (void)std::max(
        ErasingOperand{&map, key}, ErasingOperand{&map, key}, std::less<>{});
  }
  return *lookup_or_null(map, key);
}

// but a comparator of scalars changes nothing
int scalar_less_ok(std::unordered_map<int, int>& map,
                   int key,
                   int x,
                   bool compare) {
  int largest = 0;
  if (!map.contains(key)) {
    return 0;
  }
  if (compare) {
    largest = std::max(x, 1, std::less<int>{});
  }
  return largest + *lookup_or_null(map, key);
}

using IntMap = std::unordered_map<int, int>;

// a map destroyed and constructed again in its storage holds no key
int reconstructed_map_bad(IntMap& map, int key, bool rebuild) {
  if (!map.contains(key)) {
    return 0;
  }
  if (rebuild) {
    map.~IntMap();
    new (&map) IntMap;
  }
  return *lookup_or_null(map, key);
}

// constructing it again uses nothing of the destroyed map
bool reconstructed_map_ok(IntMap& map, bool rebuild, int key) {
  if (!map.contains(key)) {
    return false;
  }
  if (rebuild) {
    void* storage = &map;
    map.~IntMap();
    ::new (storage) IntMap;
  }
  return true;
}

bool reconstructed_without_lookup_ok(IntMap& map, bool rebuild) {
  if (rebuild) {
    void* storage = &map;
    map.~IntMap();
    ::new (storage) IntMap;
  }
  return true;
}

// other constructors rebuild it with other keys
int copy_reconstructed_map_bad(IntMap& map, const IntMap& other, int key) {
  if (!map.contains(key) || other.contains(key)) {
    return 0;
  }
  map.~IntMap();
  new (&map) IntMap(other);
  return *lookup_or_null(map, key);
}

int bucket_reconstructed_map_bad(IntMap& map, int key) {
  if (!map.contains(key)) {
    return 0;
  }
  map.~IntMap();
  new (&map) IntMap(16);
  return *lookup_or_null(map, key);
}

void retain_holder(MapHolder* holder);
void retain_holder_const(const MapHolder* holder);
void retain_holder_by_value(MapHolder holder);

// opaque code can keep what a holder it is given reaches, also when it
// overwrites the holder
int escaped_mutable_holder_bad(int key) {
  IntMap local;
  MapHolder holder{&local};
  retain_holder(&holder);
  if (!local.contains(key)) {
    return 0;
  }
  erase_retained(key);
  return *lookup_or_null(local, key);
}

int escaped_saved_pointer_holder_bad(MapHolder& holder, int key) {
  IntMap* map = holder.map;
  retain_holder(&holder);
  if (!map->contains(key)) {
    return 0;
  }
  erase_retained(key);
  return *lookup_or_null(*map, key);
}

int escaped_const_holder_bad(IntMap& map, int key) {
  MapHolder holder{&map};
  retain_holder_const(&holder);
  if (!map.contains(key)) {
    return 0;
  }
  erase_retained(key);
  return *lookup_or_null(map, key);
}

int escaped_by_value_holder_bad(IntMap& map, int key) {
  retain_holder_by_value(MapHolder{&map});
  if (!map.contains(key)) {
    return 0;
  }
  erase_retained(key);
  return *lookup_or_null(map, key);
}

void on_event(std::function<void()> callback);
void on_event_ref(const std::function<void()>& callback);
void fire_events();

// a callback that opaque code keeps can change the keys later
int escaped_by_value_callback_bad(int key) {
  IntMap local;
  on_event([&local, key] { local.erase(key); });
  if (!local.contains(key)) {
    return 0;
  }
  fire_events();
  return *lookup_or_null(local, key);
}

int escaped_const_ref_callback_bad(IntMap& map, int key) {
  std::function<void()> callback = [&map, key] { map.erase(key); };
  on_event_ref(callback);
  if (!map.contains(key)) {
    return 0;
  }
  fire_events();
  return *lookup_or_null(map, key);
}

IntMap& registry();

void erase_registered(int key) { registry().erase(key); }

// a callee that changes a map that an opaque getter gives changes the map of
// the caller that is that one
int getter_callee_erase_bad(IntMap& map, int key) {
  if (!map.contains(key)) {
    return 0;
  }
  erase_registered(key);
  return *lookup_or_null(map, key);
}

int getter_inline_erase_bad(IntMap& map, int key) {
  if (!map.contains(key)) {
    return 0;
  }
  registry().erase(key);
  return *lookup_or_null(map, key);
}

struct KeyHook {
  virtual void touch(IntMap& map, int key) {}
};

// an override that another file defines may change the keys
int virtual_hook_bad(KeyHook& hook, IntMap& map, int key) {
  if (!map.contains(key)) {
    return 0;
  }
  hook.touch(map, key);
  return *lookup_or_null(map, key);
}

// but not a call on an object of exactly that class
int exact_hook_ok(IntMap& map, int key) {
  KeyHook hook;
  if (!map.contains(key)) {
    return 0;
  }
  hook.touch(map, key);
  return *lookup_or_null(map, key);
}

} // namespace contains_find
