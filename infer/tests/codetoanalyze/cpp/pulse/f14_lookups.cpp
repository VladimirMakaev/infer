/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <memory>
#include <string>
#include <utility>

// Declaration-only API surface: the models, not a surrogate body, handle the
// calls.
namespace folly {
template <class Key, class = void>
struct HeterogeneousAccessHash {};
template <class Key, class = void>
struct HeterogeneousAccessEqualTo {};
namespace f14 {
namespace detail {
template <class ValuePtr>
struct ValueContainerIterator {
  using pointee = typename std::pointer_traits<ValuePtr>::element_type;
  pointee& operator*() const;
  ValuePtr operator->() const;
  ValueContainerIterator& operator++();
  friend bool operator==(ValueContainerIterator const&,
                         ValueContainerIterator const&);
  friend bool operator!=(ValueContainerIterator const&,
                         ValueContainerIterator const&);
};
template <class ValuePtr>
struct NodeContainerIterator {
  using pointee = typename std::pointer_traits<ValuePtr>::element_type;
  pointee& operator*() const;
  ValuePtr operator->() const;
  NodeContainerIterator& operator++();
  friend bool operator==(NodeContainerIterator const&,
                         NodeContainerIterator const&);
  friend bool operator!=(NodeContainerIterator const&,
                         NodeContainerIterator const&);
};

template <class Key, class Value, class Iterator>
struct F14BasicMap {
  using iterator = Iterator;
  Value& operator[](const Key&);
  iterator begin();
  iterator end();
  iterator find(const Key&);
  template <class... Args>
  std::pair<iterator, bool> emplace(Args&&... args);
  template <class... Args>
  std::pair<iterator, bool> try_emplace(const Key& key, Args&&... args);
  template <class... Args>
  iterator emplace_hint(iterator hint, Args&&... args);
  template <class Mapped>
  std::pair<iterator, bool> insert_or_assign(const Key& key, Mapped&& mapped);
  void clear();
  void rehash(std::size_t);
  void reserve(std::size_t);
  std::size_t size() const;
  bool empty() const;
  std::size_t count(const Key&) const;
  bool contains(const Key&) const;
};

template <class Key, class Iterator>
struct F14BasicSet {
  using iterator = Iterator;
  iterator begin();
  iterator end();
  iterator find(const Key&);
  std::pair<iterator, bool> insert(const Key&);
  void rehash(std::size_t);
  bool contains(const Key&) const;
};
} // namespace detail
} // namespace f14

template <class Key,
          class Value,
          class Hash = HeterogeneousAccessHash<Key>,
          class Equal = HeterogeneousAccessEqualTo<Key>,
          class Allocator = std::allocator<std::pair<const Key, Value>>>
struct F14FastMap
    : f14::detail::F14BasicMap<
          Key,
          Value,
          f14::detail::ValueContainerIterator<std::pair<const Key, Value>*>> {
  F14FastMap();
  F14FastMap(F14FastMap&& other);
  ~F14FastMap();
};
template <class Key,
          class Value,
          class Hash = HeterogeneousAccessHash<Key>,
          class Equal = HeterogeneousAccessEqualTo<Key>,
          class Allocator = std::allocator<std::pair<const Key, Value>>>
struct F14NodeMap
    : f14::detail::F14BasicMap<
          Key,
          Value,
          f14::detail::NodeContainerIterator<std::pair<const Key, Value>*>> {
  F14NodeMap();
  ~F14NodeMap();
};

template <class Key,
          class Hash = HeterogeneousAccessHash<Key>,
          class Equal = HeterogeneousAccessEqualTo<Key>,
          class Allocator = std::allocator<Key>>
struct F14FastSet
    : f14::detail::
          F14BasicSet<Key, f14::detail::ValueContainerIterator<Key const*>> {
  F14FastSet();
  ~F14FastSet();
};
template <class Key,
          class Hash = HeterogeneousAccessHash<Key>,
          class Equal = HeterogeneousAccessEqualTo<Key>,
          class Allocator = std::allocator<Key>>
struct F14NodeSet
    : f14::detail::F14BasicSet<Key,
                               f14::detail::NodeContainerIterator<Key const*>> {
  F14NodeSet();
  ~F14NodeSet();
};
} // namespace folly

namespace f14_lookups {

// ---- lookups in a map known to be empty return end() ----

int unchecked_find_in_empty_map_bad() {
  folly::F14FastMap<int, long> map;
  return map.find(1)->second;
}

int node_map_unchecked_find_in_empty_map_bad() {
  folly::F14NodeMap<int, int> map;
  return map.find(1)->second;
}

int begin_of_empty_map_bad() {
  folly::F14FastMap<int, long> map;
  return (*map.begin()).second;
}

int unchecked_find_in_empty_set_bad() {
  folly::F14FastSet<int> set;
  return *set.find(1);
}

int find_in_empty_map_checked_ok() {
  folly::F14FastMap<int, long> map;
  auto it = map.find(1);
  if (it == map.end()) {
    return 0;
  }
  return it->second;
}

int loop_over_empty_map_ok() {
  folly::F14NodeMap<int, int> map;
  int sum = 0;
  for (auto& entry : map) {
    sum += entry.second;
  }
  return sum;
}

int find_after_insertion_ok() {
  folly::F14FastMap<int, long> map;
  map[1] = 2;
  return map.find(1)->second;
}

void insert_one(folly::F14FastMap<int, long>& map) { map[1] = 2; }

int find_after_callee_insertion_ok() {
  folly::F14FastMap<int, long> map;
  insert_one(map);
  return map.find(1)->second;
}

int find_after_clear_bad() {
  folly::F14FastMap<int, long> map;
  map[1] = 2;
  map.clear();
  return map.find(1)->second;
}

int find_checked_against_end_ok(folly::F14NodeMap<int, int>& map, int key) {
  auto it = map.find(key);
  if (it != map.end()) {
    return it->second;
  }
  return 0;
}

// The analysis does not know that the key is absent from a map it is given,
// so the missing comparison with end() is not reported, as for the standard
// containers.
int find_in_given_map_unchecked_ok(folly::F14NodeMap<int, int>& map, int key) {
  return map.find(key)->second;
}

// ---- queries on a map known to be empty ----

int contains_in_empty_set_ok() {
  folly::F14FastSet<int> set;
  if (set.contains(1)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int count_in_empty_map_ok() {
  folly::F14NodeMap<int, int> map;
  if (map.count(1) != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int size_of_empty_map_ok() {
  folly::F14NodeMap<int, int> map;
  if (!map.empty() || map.size() != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int size_after_insertion_bad() {
  folly::F14NodeMap<int, int> map;
  map[1] = 2;
  if (!map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// ---- node storage: iterators are invalidated, references are not ----

int node_map_iterator_after_rehash_bad() {
  folly::F14NodeMap<int, int> map;
  map[1] = 2;
  auto it = map.find(1);
  map.rehash(64);
  return it->second;
}

// An insertion grows the table only when the key is absent and the capacity is
// used up, which the analysis cannot tell, so it invalidates no iterator of a
// node map or of a set; the second entry of a fresh table fits.
int node_map_iterator_after_insertion_ok() {
  folly::F14NodeMap<int, int> map;
  map[1] = 2;
  auto it = map.find(1);
  map.emplace(3, 4);
  return it->second;
}

int node_map_reference_after_rehash_ok() {
  folly::F14NodeMap<int, int> map;
  int& value = map[1];
  map.rehash(64);
  return value;
}

int node_map_reference_after_insertion_ok() {
  folly::F14NodeMap<int, int> map;
  int& value = map[1];
  map.emplace(3, 4);
  return value;
}

int node_map_reference_after_clear_bad() {
  folly::F14NodeMap<int, int> map;
  int& value = map[1];
  map.clear();
  return value;
}

int fast_set_iterator_after_rehash_bad() {
  folly::F14FastSet<int> set;
  set.insert(1);
  auto it = set.find(1);
  set.rehash(64);
  return *it;
}

int fast_set_iterator_after_insertion_ok() {
  folly::F14FastSet<int> set;
  set.insert(1);
  auto it = set.find(1);
  set.insert(2);
  return *it;
}

int node_set_iterator_after_rehash_bad() {
  folly::F14NodeSet<int> set;
  set.insert(1);
  auto it = set.find(1);
  set.rehash(64);
  return *it;
}

int node_set_element_reference_after_rehash_ok() {
  folly::F14NodeSet<int> set;
  set.insert(1);
  const int& element = *set.find(1);
  set.rehash(64);
  return element;
}

int node_map_entry_reference_after_rehash_ok() {
  folly::F14NodeMap<int, int> map;
  map[1] = 2;
  auto& entry = *map.find(1);
  map.rehash(64);
  return entry.second;
}

int node_map_entry_reference_after_insertion_ok() {
  folly::F14NodeMap<int, int> map;
  map[1] = 2;
  auto& entry = *map.find(1);
  map.emplace(3, 4);
  return entry.second;
}

void rehash_node_map(folly::F14NodeMap<int, int>& map) { map.rehash(64); }

int node_map_iterator_after_callee_rehash_bad() {
  folly::F14NodeMap<int, int> map;
  map[1] = 2;
  auto it = map.find(1);
  rehash_node_map(map);
  return it->second;
}

int node_map_entry_reference_after_callee_rehash_ok() {
  folly::F14NodeMap<int, int> map;
  map[1] = 2;
  auto& entry = *map.find(1);
  rehash_node_map(map);
  return entry.second;
}

bool node_map_iterator_compared_after_rehash_bad() {
  folly::F14NodeMap<int, int> map;
  map[1] = 2;
  auto it = map.find(1);
  map.rehash(64);
  return it == map.end();
}

int node_map_reference_after_rehash_and_clear_bad() {
  folly::F14NodeMap<int, int> map;
  int& value = map[1];
  value = 2;
  map.rehash(64);
  map.clear();
  return value;
}

// The analysis tracks the last entry inserted, the one clear() is seen to
// destroy.
int FN_node_map_reference_after_insertion_and_clear_bad() {
  folly::F14NodeMap<int, int> map;
  int& value = map[1];
  value = 2;
  map.emplace(3, 4);
  map.clear();
  return value;
}

int node_map_iterator_after_duplicate_insertion_ok() {
  folly::F14NodeMap<int, int> map;
  map[1] = 2;
  auto it = map.find(1);
  map.try_emplace(1, 3);
  return it->second;
}

int node_map_iterator_after_reserved_insertion_ok() {
  folly::F14NodeMap<int, int> map;
  map.reserve(100);
  map[1] = 2;
  auto it = map.find(1);
  map.try_emplace(2, 3);
  return it->second;
}

void insert_existing_key(folly::F14NodeMap<int, int>& map) {
  map.try_emplace(1, 3);
}

int node_map_iterator_after_callee_insertion_ok() {
  folly::F14NodeMap<int, int> map;
  map[1] = 2;
  auto it = map.find(1);
  insert_existing_key(map);
  return it->second;
}

int node_set_iterator_after_duplicate_insertion_ok() {
  folly::F14NodeSet<int> set;
  set.insert(1);
  auto it = set.find(1);
  set.insert(1);
  return *it;
}

int null_after_node_map_insertion_bad() {
  folly::F14NodeMap<int, int> map;
  map[1] = 2;
  auto it = map.find(1);
  map.try_emplace(1, 3);
  int value = it->second;
  int* p = nullptr;
  return value + *p;
}

// ---- a miss compares an iterator of its own with end() ----

long lookup_after_miss_ok() {
  folly::F14FastMap<int, long> map;
  map[1] = 2;
  if (map.find(2) == map.end()) {
    return map.find(1)->second;
  }
  return 0;
}

long begin_after_miss_ok() {
  folly::F14FastMap<int, long> map;
  map[1] = 2;
  if (map.find(2) == map.end()) {
    return map.begin()->second;
  }
  return 0;
}

long null_after_lookup_after_miss_bad() {
  folly::F14FastMap<int, long> map;
  map[1] = 2;
  if (map.find(2) == map.end()) {
    long value = map.find(1)->second;
    int* p = nullptr;
    return value + *p;
  }
  return 0;
}

// ---- a moved-from map has unknown contents ----

int null_after_move_bad() {
  folly::F14FastMap<int, long> map;
  map[1] = 2;
  folly::F14FastMap<int, long> moved(std::move(map));
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

void move_away(folly::F14FastMap<int, long>& map) {
  folly::F14FastMap<int, long> moved(std::move(map));
}

int null_after_move_in_callee_bad() {
  folly::F14FastMap<int, long> map;
  map[1] = 2;
  move_away(map);
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// ---- what the entries own ----

struct Owner {
  int* pointer;
  ~Owner() { delete pointer; }
};

void node_map_owner_value_ok() {
  folly::F14NodeMap<int, Owner> map;
  map[1].pointer = new int(7);
}

void node_map_unique_value_ok() {
  folly::F14NodeMap<int, std::unique_ptr<int>> map;
  map[1].reset(new int(7));
}

void node_map_emplaced_owner_ok() {
  folly::F14NodeMap<int, std::unique_ptr<int>> map;
  map.try_emplace(1, new int(7));
}

// A value map keeps nothing an insertion is given.
void FP_fast_map_emplaced_owner_ok() {
  folly::F14FastMap<int, std::unique_ptr<int>> map;
  map.try_emplace(1, new int(7));
}

void node_map_owner_values_ok() {
  folly::F14NodeMap<int, std::unique_ptr<int>> map;
  map[1].reset(new int(1));
  map[2].reset(new int(2));
}

void store_owner(folly::F14NodeMap<int, std::unique_ptr<int>>& map, int key) {
  map[key].reset(new int(key));
}

void owners_stored_by_callee_ok() {
  folly::F14NodeMap<int, std::unique_ptr<int>> map;
  store_owner(map, 1);
  store_owner(map, 2);
}

// What an insertion into a node map or a set is given by non-const reference
// may be kept, as for an unknown call.
void FN_node_map_emplaced_pointee_leak_bad() {
  folly::F14NodeMap<int, int*> map;
  map.emplace(1, new int(7));
}

// A bool built from a pointer keeps nothing of it.
void bool_value_from_pointer_leak_bad() {
  folly::F14FastMap<int, bool> map;
  map.try_emplace(1, new int(7));
}

void given_map_bool_value_from_pointer_leak_bad(
    folly::F14FastMap<int, bool>& map) {
  map.try_emplace(1, new int(7));
}

// try_emplace constructs nothing for a key the map holds.
void rejected_try_emplace_leak_bad() {
  folly::F14FastMap<int, std::unique_ptr<int>> map;
  map[1].reset(new int(1));
  map.try_emplace(1, new int(7));
}

void given_map_rejected_try_emplace_leak_bad(
    folly::F14FastMap<int, std::unique_ptr<int>>& map) {
  map[1].reset(new int(1));
  map.try_emplace(1, new int(7));
}

void given_map_rejected_emplace_hint_leak_bad(
    folly::F14FastMap<int, std::unique_ptr<int>>& map) {
  map[1].reset(new int(1));
  map.emplace_hint(map.end(), 1, new int(7));
}

void given_map_class_key_bool_value_leak_bad(
    folly::F14FastMap<std::string, bool>& map) {
  map.try_emplace(std::string("name"), new int(7));
}

// Overwriting an entry drops the raw pointer it held.
void given_map_overwritten_pointer_leak_bad(folly::F14FastMap<int, int*>& map) {
  map[1] = new int(7);
  map.insert_or_assign(1, nullptr);
}

void given_map_overwritten_pointer_deleted_ok(
    folly::F14FastMap<int, int*>& map) {
  int* pointer = new int(7);
  map[1] = pointer;
  map.insert_or_assign(1, nullptr);
  delete pointer;
}

void given_node_map_overwritten_pointer_leak_bad(
    folly::F14NodeMap<int, int*>& map) {
  map[1] = new int(7);
  map.insert_or_assign(1, nullptr);
}

// clear() destroys the entries: raw pointers they held leak, owners free
// theirs.
void given_map_pointee_clear_leak_bad(folly::F14FastMap<int, int*>& map) {
  map[1] = new int(7);
  map.clear();
}

void owner_values_clear_ok() {
  folly::F14FastMap<int, std::unique_ptr<int>> map;
  map[1].reset(new int(7));
  map.clear();
}

// Inserting another key replaces the entry of a value map before clear().
void FP_given_map_owner_values_clear_ok(
    folly::F14FastMap<int, std::unique_ptr<int>>& map) {
  map[1].reset(new int(7));
  map[2].reset(new int(8));
  map.clear();
}

void fast_set_pointer_leak_bad() {
  folly::F14FastSet<int*> set;
  set.insert(new int(7));
}

void fast_set_pointer_cleanup_ok() {
  folly::F14FastSet<int*> set;
  int* pointer = new int(7);
  set.insert(pointer);
  delete pointer;
}

// An argument passed by const reference is only read, as for an unknown call.
void FP_node_set_inserted_pointer_ok(folly::F14NodeSet<int*>& set) {
  set.insert(new int(7));
}

void node_map_pointee_leak_bad() {
  folly::F14NodeMap<int, int*> map;
  map[1] = new int(7);
}

void node_map_pointee_cleanup_ok() {
  folly::F14NodeMap<int, int*> map;
  map[1] = new int(7);
  delete map[1];
}

struct NonOwner {
  int* pointer;
  ~NonOwner() {}
};

// As for the standard containers, an element's destructor is assumed to release
// what the element holds.
void FN_node_map_nonowner_pointee_leak_bad() {
  folly::F14NodeMap<int, NonOwner> map;
  map[1].pointer = new int(7);
}

} // namespace f14_lookups
