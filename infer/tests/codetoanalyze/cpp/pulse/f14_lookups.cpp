/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstring>
#include <initializer_list>
#include <iterator>
#include <memory>
#include <utility>

// Declaration-only API surface: the models, not a surrogate body, handle the
// calls. As in folly, vector storage declares its own begin() and end() and
// compares and dereferences its iterators through a facade.
namespace folly {
template <class Key, class = void>
struct HeterogeneousAccessHash {};
template <class Key, class = void>
struct HeterogeneousAccessEqualTo {};
struct F14HashToken {};
namespace detail {
template <class Derived, class Value>
struct IteratorFacade {
  Value& operator*() const;
  Value* operator->() const;
  Derived& operator++();
  friend bool operator==(Derived const&, Derived const&);
  friend bool operator!=(Derived const&, Derived const&);
};
} // namespace detail
namespace f14 {
namespace detail {
template <class ValuePtr>
struct ValueContainerIterator {
  using pointee = typename std::pointer_traits<ValuePtr>::element_type;
  using const_type = ValueContainerIterator<const pointee*>;
  ValueContainerIterator();
  operator const_type() const;
  pointee& operator*() const;
  ValuePtr operator->() const;
  ValueContainerIterator& operator++();
  friend bool operator==(ValueContainerIterator const&,
                         ValueContainerIterator const&);
  friend bool operator!=(ValueContainerIterator const&,
                         ValueContainerIterator const&);
};
template <class ValuePtr>
struct VectorContainerIterator
    : folly::detail::IteratorFacade<
          VectorContainerIterator<ValuePtr>,
          typename std::pointer_traits<ValuePtr>::element_type> {
  using const_type = VectorContainerIterator;
};
template <class ValuePtr>
struct NodeContainerIterator {
  using pointee = typename std::pointer_traits<ValuePtr>::element_type;
  using const_type = NodeContainerIterator;
  pointee& operator*() const;
  ValuePtr operator->() const;
  friend bool operator==(NodeContainerIterator const&,
                         NodeContainerIterator const&);
};

template <class Key, class Value, class Hash, class Iterator>
struct F14BasicMap {
  using iterator = Iterator;
  using const_iterator = typename Iterator::const_type;
  F14BasicMap& operator=(F14BasicMap&& other);
  Value& operator[](const Key&);
  iterator begin();
  iterator end();
  const_iterator end() const;
  const_iterator cend() const;
  iterator find(const Key&);
  const_iterator find(const Key&) const;
  std::pair<iterator, iterator> equal_range(const Key&);
  F14HashToken prehash(const Key&) const;
  iterator find(const F14HashToken&, const Key&);
  // a lookup by another type, under transparent policies
  template <class K, class H = Hash, class = typename H::is_transparent>
  iterator find(const K&);
  template <class... Args>
  std::pair<iterator, bool> try_emplace(const Key& key, Args&&... args);
  void insert(std::initializer_list<std::pair<const Key, Value>>);
  void clear();
  std::size_t erase(const Key&);
  void reserve(std::size_t);
  std::size_t size() const;
  bool empty() const;
  std::size_t count(const Key&) const;
  bool contains(const Key&) const;
};

template <class Key, class Value, class Hash>
struct F14VectorMapImpl
    : F14BasicMap<Key,
                  Value,
                  Hash,
                  VectorContainerIterator<std::pair<const Key, Value>*>> {
  using iterator = VectorContainerIterator<std::pair<const Key, Value>*>;
  iterator begin();
  iterator end();
};

template <class Key, class Iterator>
struct F14BasicSet {
  using iterator = Iterator;
  iterator find(const Key&);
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
          Hash,
          f14::detail::ValueContainerIterator<std::pair<const Key, Value>*>> {
  F14FastMap();
  F14FastMap(const F14FastMap& other);
  F14FastMap(F14FastMap&& other);
  F14FastMap& operator=(F14FastMap&& other) = default;
  ~F14FastMap();
};
template <class Key,
          class Value,
          class Hash = HeterogeneousAccessHash<Key>,
          class Equal = HeterogeneousAccessEqualTo<Key>,
          class Allocator = std::allocator<std::pair<const Key, Value>>>
struct F14ValueMap
    : f14::detail::F14BasicMap<
          Key,
          Value,
          Hash,
          f14::detail::ValueContainerIterator<std::pair<const Key, Value>*>> {
  F14ValueMap();
  ~F14ValueMap();
};
template <class Key,
          class Value,
          class Hash = HeterogeneousAccessHash<Key>,
          class Equal = HeterogeneousAccessEqualTo<Key>,
          class Allocator = std::allocator<std::pair<const Key, Value>>>
struct F14VectorMap : f14::detail::F14VectorMapImpl<Key, Value, Hash> {
  F14VectorMap();
  ~F14VectorMap();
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
          Hash,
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
} // namespace folly

namespace f14_lookups {

// ---- lookups in a map known to be empty return end() ----

long unchecked_find_in_empty_map_bad() {
  folly::F14FastMap<int, long> map;
  return map.find(1)->second;
}

long value_map_unchecked_find_in_empty_map_bad() {
  folly::F14ValueMap<int, long> map;
  return map.find(1)->second;
}

long begin_of_empty_map_bad() {
  folly::F14FastMap<int, long> map;
  return (*map.begin()).second;
}

long copy_of_find_in_empty_map_bad() {
  folly::F14FastMap<int, long> map;
  auto it = map.find(1);
  auto copy = it;
  return copy->second;
}

long find_in_empty_map_checked_ok() {
  folly::F14FastMap<int, long> map;
  auto it = map.find(1);
  if (it == map.end()) {
    return 0;
  }
  return it->second;
}

long loop_over_empty_map_ok() {
  folly::F14FastMap<int, long> map;
  long sum = 0;
  for (auto& entry : map) {
    sum += entry.second;
  }
  return sum;
}

long find_after_insertion_ok() {
  folly::F14FastMap<int, long> map;
  map[1] = 2;
  return map.find(1)->second;
}

void insert_one(folly::F14FastMap<int, long>& map) { map[1] = 2; }

long find_after_callee_insertion_ok() {
  folly::F14FastMap<int, long> map;
  insert_one(map);
  return map.find(1)->second;
}

long find_after_try_emplace_ok() {
  folly::F14FastMap<int, long> map;
  map.try_emplace(1, 2);
  return map.find(1)->second;
}

long find_after_list_insertion_ok() {
  folly::F14FastMap<int, long> map;
  map.insert({{1, 2}});
  return map.find(1)->second;
}

// A list or range insertion makes the emptiness of the map unknown, even for
// an empty list.
long FN_find_after_empty_list_insertion_bad() {
  folly::F14FastMap<int, long> map;
  map.insert({});
  return map.find(1)->second;
}

void opaque_mutation(folly::F14FastMap<int, long>& map);

long find_after_unknown_mutation_ok() {
  folly::F14FastMap<int, long> map;
  opaque_mutation(map);
  return map.find(1)->second;
}

long find_after_clear_bad() {
  folly::F14FastMap<int, long> map;
  map[1] = 2;
  map.clear();
  return map.find(1)->second;
}

long find_checked_against_end_ok(folly::F14FastMap<int, long>& map, int key) {
  auto it = map.find(key);
  if (it != map.end()) {
    return it->second;
  }
  return 0;
}

// The analysis does not know that the key is absent from a map it is given,
// so the missing comparison with end() is not reported, as for the standard
// containers.
long find_in_given_map_unchecked_ok(folly::F14FastMap<int, long>& map,
                                    int key) {
  return map.find(key)->second;
}

// ---- queries on a map known to be empty ----

int contains_in_empty_map_ok() {
  folly::F14FastMap<int, long> map;
  if (map.contains(1)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int count_in_empty_map_ok() {
  folly::F14ValueMap<int, long> map;
  if (map.count(1) != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int size_of_empty_map_ok() {
  folly::F14VectorMap<int, long> map;
  if (!map.empty() || map.size() != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int size_after_insertion_bad() {
  folly::F14FastMap<int, long> map;
  map[1] = 2;
  if (!map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int contains_after_clear_ok() {
  folly::F14FastMap<int, long> map;
  map[1] = 2;
  map.clear();
  if (map.contains(1)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int empty_after_reserve_ok() {
  folly::F14FastMap<int, long> map;
  map.reserve(10);
  if (!map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// ---- a lookup in a map that may hold the key has no position ----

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

// ---- guards on iterators of unknown position are not decided ----

long nonempty_begin_guard_ok() {
  folly::F14FastMap<int, long> map;
  map[1] = 2;
  auto it = map.begin();
  if (it == map.end()) {
    return it->second;
  }
  return 0;
}

long inserted_iterator_guard_ok() {
  folly::F14FastMap<int, long> map;
  auto it = map.try_emplace(1, 2).first;
  if (it == map.end()) {
    return it->second;
  }
  return 0;
}

long found_key_guard_ok() {
  folly::F14FastMap<int, long> map;
  map[1] = 2;
  auto it = map.find(1);
  if (it == map.end()) {
    return it->second;
  }
  return 0;
}

int insertion_results_are_valid_bad() {
  folly::F14FastMap<int, long> map;
  bool first = map.try_emplace(1, 1).first != map.end();
  bool second = map.try_emplace(2, 2).first != map.end();
  if (first && second) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// Only an iterator known to be at the end is checked, so a dereference guarded
// by a comparison with end() of an iterator of unknown position is not
// reported.
long FN_begin_of_given_map_guard_bad(folly::F14FastMap<int, long>& map) {
  auto it = map.begin();
  if (it == map.end()) {
    return it->second;
  }
  return 0;
}

long FN_missing_key_guard_bad() {
  folly::F14FastMap<int, long> map;
  map[1] = 2;
  auto it = map.find(2);
  if (it == map.end()) {
    return it->second;
  }
  return 0;
}

// ---- a copy of an iterator is at the same position as its source ----

long copied_iterator_guard_ok(folly::F14FastMap<int, long>& map) {
  auto it = map.find(1);
  auto copy = it;
  if (it != map.end() && copy == map.end()) {
    return copy->second;
  }
  return 0;
}

long assigned_iterator_guard_ok(folly::F14ValueMap<int, long>& map) {
  auto it = map.find(1);
  auto copy = map.find(2);
  copy = it;
  if (it != map.end() && copy == map.end()) {
    return copy->second;
  }
  return 0;
}

long FN_copied_iterator_at_end_bad(folly::F14FastMap<int, long>& map) {
  auto it = map.find(1);
  auto copy = it;
  if (it == map.end()) {
    return copy->second;
  }
  return 0;
}

// ---- a copy or a comparison in a callee keeps a lookup at the end ----

using ValueMap = folly::F14ValueMap<int, long>;
using ValueIterator = ValueMap::iterator;

ValueIterator copy_of(const ValueIterator& it) { return it; }

void assign_to(ValueIterator& target, const ValueIterator& source) {
  target = source;
}

bool is_end_of(ValueMap& map, const ValueIterator& it) {
  return it == map.end();
}

long callee_copy_keeps_source_position_ok(ValueMap& map) {
  auto it = map.find(1);
  auto saved = it;
  (void)copy_of(it);
  if (saved != map.end() && it == map.end()) {
    return it->second;
  }
  return 0;
}

long callee_copy_keeps_earlier_copy_position_ok(ValueMap& map) {
  auto it = map.find(1);
  auto saved = it;
  (void)copy_of(it);
  if (it != map.end() && saved == map.end()) {
    return saved->second;
  }
  return 0;
}

long checked_iterator_copied_in_callee_ok(ValueMap& map) {
  auto it = map.find(1);
  if (it != map.end()) {
    auto copy = copy_of(it);
    if (copy == map.end()) {
      return copy->second;
    }
  }
  return 0;
}

long end_replaced_by_entry_in_callee_ok(ValueMap& other) {
  ValueMap map;
  auto it = map.end();
  auto found = other.find(1);
  if (found != other.end()) {
    assign_to(it, found);
    return it->second;
  }
  return 0;
}

long empty_lookup_copied_in_callee_bad() {
  ValueMap map;
  auto it = map.find(1);
  auto copy = copy_of(it);
  return copy->second;
}

long empty_lookup_assigned_in_callee_bad() {
  ValueMap map;
  ValueMap other;
  other[1] = 2;
  auto it = other.begin();
  assign_to(it, map.find(1));
  return it->second;
}

int empty_lookup_checked_in_callee_ok() {
  ValueMap map;
  auto it = map.find(1);
  if (!is_end_of(map, it)) {
    return it->second;
  }
  return 0;
}

void replace_with_entry(ValueIterator& target, ValueMap& map) {
  map[1] = 2;
  target = map.find(1);
}

long empty_lookup_replaced_by_entry_in_callee_ok() {
  ValueMap map;
  auto it = map.find(1);
  replace_with_entry(it, map);
  return it->second;
}

int empty_lookup_replaced_by_entry_in_callee_bad() {
  ValueMap map;
  auto it = map.find(1);
  replace_with_entry(it, map);
  if (it != map.end()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

void assign_insertion_result(ValueIterator& target, ValueMap& map) {
  auto source = map.try_emplace(1, 2).first;
  target = source;
}

long insertion_result_assigned_in_callee_ok() {
  ValueMap map;
  auto it = map.begin();
  assign_insertion_result(it, map);
  return it->second;
}

// A whole-object copy of the bytes takes the position of its source along.
void copy_bytes(ValueIterator& target, const ValueIterator& source) {
  std::memcpy(&target, &source, sizeof(ValueIterator));
}

long empty_lookup_replaced_by_bytes_in_callee_ok(ValueMap& other) {
  ValueMap map;
  auto it = map.find(1);
  auto entry = other.find(1);
  copy_bytes(it, entry);
  return it->second;
}

int empty_lookup_replaced_by_bytes_in_callee_bad(ValueMap& other) {
  ValueMap map;
  auto it = map.find(1);
  auto entry = other.find(1);
  copy_bytes(it, entry);
  if (it != map.end()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

long empty_lookup_replaced_by_bytes_ok(ValueMap& other) {
  ValueMap map;
  auto it = map.find(1);
  auto entry = other.find(1);
  std::memcpy(&it, &entry, sizeof(ValueIterator));
  return it->second;
}

long empty_lookup_copied_by_bytes_bad() {
  ValueMap map;
  ValueMap other;
  other[1] = 2;
  auto it = other.find(1);
  auto miss = map.find(1);
  copy_bytes(it, miss);
  return it->second;
}

// A dereference of end() itself is not checked: whether a path reaches it
// depends on the positions of other iterators, which are not known.
long FN_entry_replaced_by_end_in_callee_bad() {
  ValueMap map;
  map[1] = 2;
  auto it = map.begin();
  assign_to(it, map.end());
  return it->second;
}

long FN_dereference_of_end_bad() {
  ValueMap map;
  return map.end()->second;
}

// The result of an insertion has no position, so its comparison with end() in
// a callee is not decided.
int FP_inserted_iterator_checked_in_callee_ok() {
  ValueMap map;
  auto it = map.try_emplace(1, 2).first;
  if (is_end_of(map, it)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int end_checked_in_callee_bad() {
  ValueMap map;
  auto it = map.find(1);
  if (is_end_of(map, it)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// ---- the past-the-end iterators of value storage are all equal ----

long ends_of_two_maps_are_equal_ok() {
  ValueMap first;
  ValueMap second;
  if (first.end() != second.end()) {
    return first.end()->second;
  }
  return 0;
}

int miss_compared_with_end_of_another_map_bad() {
  ValueMap first;
  ValueMap second;
  if (first.find(1) == second.end()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

long miss_compared_with_end_of_another_map_ok() {
  ValueMap first;
  ValueMap second;
  auto it = first.find(1);
  if (it != second.end()) {
    return it->second;
  }
  return 0;
}

// A value-initialized iterator is past the end, as end() is.
long value_initialized_iterator_compared_with_empty_lookup_ok() {
  ValueMap map;
  ValueIterator past_the_end{};
  auto it = map.find(1);
  if (past_the_end != it) {
    return it->second;
  }
  return 0;
}

int value_initialized_iterator_compared_with_end_ok() {
  ValueMap map;
  ValueIterator past_the_end{};
  if (past_the_end != map.end()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int value_initialized_iterator_compared_with_end_bad() {
  ValueMap map;
  ValueIterator past_the_end{};
  if (past_the_end == map.end()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// ---- under transparent policies a lookup may name any key ----

struct ShiftedHash {
  using is_transparent = void;
  std::size_t operator()(int key) const;
  std::size_t operator()(unsigned long key) const;
};

struct ShiftedEqual {
  using is_transparent = void;
  bool operator()(int key, unsigned long other) const;
};

using ShiftedMap = folly::F14ValueMap<int, long, ShiftedHash, ShiftedEqual>;

int heterogeneous_lookup_miss_bad() {
  ShiftedMap map;
  map[1] = 2;
  if (map.find(1UL) == map.end()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int heterogeneous_lookup_hit_bad() {
  ShiftedMap map;
  map[1] = 2;
  if (map.find(1UL) != map.end()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// ---- iterators of unknown position add no report ----

long repeated_lookup_of_one_key_ok() {
  ValueMap map;
  map[1] = 2;
  auto first = map.find(1);
  auto second = map.find(1);
  if (first != map.end() && second == map.end()) {
    return second->second;
  }
  return 0;
}

long repeated_lookup_in_given_map_ok(ValueMap& map) {
  auto first = map.find(1);
  auto second = map.find(1);
  if (first != map.end() && second == map.end()) {
    return second->second;
  }
  return 0;
}

struct PlainHash {
  std::size_t operator()(int key) const;
};

long lookup_under_custom_hash_guard_ok() {
  folly::F14ValueMap<int, long, PlainHash> map;
  map[1] = 2;
  auto it = map.find(1);
  if (it == map.end()) {
    return it->second;
  }
  return 0;
}

bool same(const ValueIterator& left, const ValueIterator& right) {
  return left == right;
}

long ends_compared_in_helper_ok() {
  ValueMap map;
  return same(map.end(), map.end()) ? 0 : map.end()->second;
}

long entry_compared_with_end_in_helper_ok() {
  ValueMap map;
  auto entry = map.try_emplace(1, 2).first;
  return same(entry, map.end()) ? map.end()->second : 0;
}

long begin_after_erase_of_sole_key_ok() {
  ValueMap map;
  map[1] = 2;
  map.erase(1);
  if (map.begin() != map.end()) {
    return map.end()->second;
  }
  return 0;
}

long empty_lookup_compared_in_helper_ok() {
  ValueMap map;
  auto it = map.find(1);
  return same(it, map.end()) ? 0 : it->second;
}

bool different(ValueIterator left, ValueIterator right) {
  return left != right;
}

long empty_lookup_compared_in_by_value_helper_ok() {
  ValueMap map;
  auto it = map.find(1);
  if (different(it, map.end())) {
    return it->second;
  }
  return 0;
}

int empty_lookup_compared_in_helper_bad() {
  ValueMap map;
  auto it = map.find(1);
  if (same(it, map.end())) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int entry_compared_in_by_value_helper_bad() {
  ValueMap map;
  map[1] = 2;
  auto it = map.find(1);
  if (different(it, map.end())) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// ---- a lookup in an empty map compared with another end() is not reported
// ----

using ConstValueIterator = ValueMap::const_iterator;

long empty_lookup_compared_with_converted_end_ok() {
  ValueMap map;
  const ValueMap& view = map;
  auto it = view.find(1);
  ConstValueIterator end = map.end();
  if (it != end) {
    return it->second;
  }
  return 0;
}

ConstValueIterator end_as_const(ValueMap& map) { return map.end(); }

bool different_as_const(const ConstValueIterator& left,
                        const ConstValueIterator& right) {
  return left != right;
}

long empty_lookup_compared_with_converted_end_in_callee_ok() {
  ValueMap map;
  const ValueMap& view = map;
  auto it = view.find(1);
  if (different_as_const(it, end_as_const(map))) {
    return it->second;
  }
  return 0;
}

int converted_end_compared_with_end_ok() {
  ValueMap map;
  ConstValueIterator end = map.end();
  if (end != map.cend()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int converted_entry_compared_with_end_bad() {
  ValueMap map;
  ConstValueIterator entry = map.try_emplace(1, 2).first;
  if (entry != map.cend()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

long empty_lookup_compared_with_std_end_ok() {
  ValueMap map;
  auto it = map.find(1);
  if (it != std::end(map)) {
    return it->second;
  }
  return 0;
}

ValueIterator lookup_of(ValueMap& map) { return map.find(1); }

long empty_lookup_compared_with_lookup_in_callee_ok() {
  ValueMap map;
  auto it = map.find(1);
  if (different(it, lookup_of(map))) {
    return it->second;
  }
  return 0;
}

long empty_lookup_compared_with_equal_range_ok() {
  ValueMap map;
  auto it = map.find(1);
  if (it != map.equal_range(1).second) {
    return it->second;
  }
  return 0;
}

long empty_lookup_compared_with_prehashed_lookup_ok() {
  ValueMap map;
  auto it = map.find(1);
  auto token = map.prehash(1);
  if (it != map.find(token, 1)) {
    return it->second;
  }
  return 0;
}

// ---- a moved-from map has unknown contents, a copied one keeps them ----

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

int null_after_move_assignment_bad() {
  folly::F14FastMap<int, long> map;
  map[1] = 2;
  folly::F14FastMap<int, long> other;
  other = std::move(map);
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

long find_in_move_constructed_map_ok() {
  folly::F14FastMap<int, long> map;
  map[1] = 2;
  folly::F14FastMap<int, long> moved(std::move(map));
  return moved.find(1)->second;
}

long find_after_move_assignment_ok() {
  folly::F14FastMap<int, long> map;
  map[1] = 2;
  folly::F14FastMap<int, long> other;
  other = std::move(map);
  return other.find(1)->second;
}

int empty_after_copy_ok() {
  folly::F14FastMap<int, long> map;
  map[1] = 2;
  folly::F14FastMap<int, long> copy(map);
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// ---- vector storage keeps its earlier model ----

// Its iterators compare and dereference through a facade, which is not
// modelled, so its lookups are not decided.
long FN_vector_map_unchecked_find_in_empty_map_bad() {
  folly::F14VectorMap<int, long> map;
  return map.find(1)->second;
}

long vector_map_find_in_empty_map_checked_ok() {
  folly::F14VectorMap<int, long> map;
  auto it = map.find(1);
  if (it != map.end()) {
    return it->second;
  }
  return 0;
}

// ---- node maps and sets are not modelled ----

int FN_node_map_unchecked_find_in_empty_map_bad() {
  folly::F14NodeMap<int, int> map;
  return map.find(1)->second;
}

int FN_set_unchecked_find_in_empty_set_bad() {
  folly::F14FastSet<int> set;
  return *set.find(1);
}

} // namespace f14_lookups
