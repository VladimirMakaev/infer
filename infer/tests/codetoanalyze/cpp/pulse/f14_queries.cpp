/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <cstddef>
#include <initializer_list>
#include <memory>
#include <utility>

// Declaration-only API surface: the models, not a surrogate body, handle the
// calls; an unmodelled call is an unknown call.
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
};

template <class Key, class Value, class Hash, class Iterator>
struct F14BasicMap {
  using iterator = Iterator;
  F14BasicMap& operator=(const F14BasicMap& other);
  F14BasicMap& operator=(F14BasicMap&& other);
  Value& operator[](const Key&);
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
                  ValueContainerIterator<std::pair<const Key, Value>*>> {
  std::size_t erase(const Key&);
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
  F14FastMap& operator=(const F14FastMap& other) = default;
  F14FastMap& operator=(F14FastMap&& other) = default;
  ~F14FastMap();
  void swap(F14FastMap& other);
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

template <class Key, class Value, class Pred>
std::size_t erase_if(F14FastMap<Key, Value>& map, Pred pred);
} // namespace folly

namespace f14_queries {

using Map = folly::F14FastMap<int, long>;

// ---- queries on a map known to be empty ----

int contains_in_empty_map_ok() {
  Map map;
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

int contains_after_clear_ok() {
  Map map;
  map[1] = 2;
  map.clear();
  if (map.contains(1)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int empty_after_reserve_ok() {
  Map map;
  map.reserve(10);
  if (!map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int empty_map_is_empty_bad() {
  Map map;
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

void clear_map(Map& map) { map.clear(); }

// The facts do not cross a call to the program's code.
int FP_contains_after_callee_clear_ok() {
  Map map;
  map[1] = 2;
  clear_map(map);
  if (map.contains(1)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int empty_after_callee_clear_bad() {
  Map map;
  map[1] = 2;
  clear_map(map);
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// ---- queries on a map known to have entries ----

int empty_after_insertion_ok() {
  Map map;
  map[1] = 2;
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int nonempty_after_insertion_bad() {
  Map map;
  map[1] = 2;
  if (!map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int size_after_insertion_bad() {
  Map map;
  map[1] = 2;
  if (map.size() > 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int contains_after_insertion_bad() {
  Map map;
  map[1] = 2;
  if (map.contains(1)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int size_after_try_emplace_ok() {
  Map map;
  map.try_emplace(1, 2);
  if (map.size() == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int empty_after_try_emplace_ok() {
  Map map;
  map.try_emplace(1, 2);
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int repeated_size_ok() {
  Map map;
  map[1] = 2;
  const auto n = map.size();
  if (n != map.size()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int repeated_size_after_clear_ok() {
  Map map;
  map[1] = 2;
  map.clear();
  const auto n = map.size();
  if (n != map.size()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int given_map_repeated_size_ok(Map& map) {
  const auto n = map.size();
  if (n != map.size()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// The copy constructor may allocate, and the program may replace the
// allocation function, so only the map being made keeps its fact.
int FP_empty_after_copy_ok() {
  Map map;
  map[1] = 2;
  Map copy(map);
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int empty_after_empty_list_insertion_into_filled_map_ok() {
  Map map;
  map[1] = 2;
  map.insert({});
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

void insert_one(Map& map) { map[1] = 2; }

// The facts do not cross a call to the program's code.
int FP_empty_after_callee_insertion_ok() {
  Map map;
  insert_one(map);
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int given_map_empty_after_insertion_ok(Map& map) {
  map[1] = 2;
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// ---- other changes make the emptiness unknown ----

int empty_after_empty_list_insertion_bad() {
  Map map;
  map.insert({});
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int empty_after_erase_bad() {
  Map map;
  map[1] = 2;
  map.erase(1);
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int vector_map_empty_after_erase_bad() {
  folly::F14VectorMap<int, long> map;
  map[1] = 2;
  map.erase(1);
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

void erase_one(Map& map) { map.erase(1); }

int empty_after_callee_erase_bad() {
  Map map;
  map[1] = 2;
  erase_one(map);
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

void opaque_mutation(Map& map);

int empty_after_unknown_mutation_bad() {
  Map map;
  map[1] = 2;
  opaque_mutation(map);
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int empty_after_move_bad() {
  Map map;
  map[1] = 2;
  Map moved(std::move(map));
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

void move_away(Map& map) { Map moved(std::move(map)); }

int empty_after_move_in_callee_bad() {
  Map map;
  map[1] = 2;
  move_away(map);
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int empty_after_move_assignment_bad() {
  Map map;
  map[1] = 2;
  Map other;
  other = std::move(map);
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int empty_after_copy_assignment_bad() {
  Map map;
  map[1] = 2;
  Map other;
  map = other;
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int empty_after_swap_bad() {
  Map map;
  map[1] = 2;
  Map other;
  map.swap(other);
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int given_map_empty_bad(Map& map) {
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// ---- code of the program that the models skip may change any map ----

struct InsertOnConstruction {
  explicit InsertOnConstruction(Map& map) { map[1] = 2; }
};

int contains_after_value_construction_bad() {
  Map map;
  folly::F14FastMap<int, InsertOnConstruction> other;
  other.try_emplace(2, map);
  if (map.contains(1)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct InsertOnDestruction {
  Map* map;
  explicit InsertOnDestruction(Map* map) : map(map) {}
  ~InsertOnDestruction() { (*map)[1] = 2; }
};

int contains_after_value_destruction_bad() {
  Map map;
  folly::F14FastMap<int, InsertOnDestruction> other;
  other.try_emplace(2, &map);
  other.clear();
  if (map.contains(1)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct InsertOnTest {
  Map* map;
  bool operator()(const std::pair<const int, long>&) const {
    (*map)[1] = 2;
    return true;
  }
};

int contains_after_predicate_bad() {
  Map map;
  Map other;
  other[1] = 2;
  folly::erase_if(other, InsertOnTest{&map});
  if (map.contains(1)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

using MapBase = folly::f14::detail::F14BasicMap<
    int,
    long,
    folly::HeterogeneousAccessHash<int>,
    folly::f14::detail::ValueContainerIterator<std::pair<const int, long>*>>;

int empty_after_clear_through_base_bad() {
  Map map;
  map[1] = 2;
  static_cast<MapBase&>(map).clear();
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

void clear_through_base(MapBase& base) { base.clear(); }

int empty_after_callee_clear_through_base_bad() {
  Map map;
  map[1] = 2;
  clear_through_base(map);
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// ---- the queries agree with each other ----

int nonempty_map_with_zero_size_ok() {
  Map map;
  map[1] = 2;
  if (!map.empty() && map.size() == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int zero_size_of_nonempty_map_ok() {
  Map map;
  map[1] = 2;
  if (map.size() == 0 && !map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

void do_nothing() {}

int equal_size_across_call_ok() {
  Map map;
  const auto n = map.size();
  do_nothing();
  if (n != map.size()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int equal_emptiness_across_call_ok() {
  Map map;
  const bool was_empty = map.empty();
  do_nothing();
  if (was_empty != map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

} // namespace f14_queries

// ---- code the models do not see may change any map ----

namespace f14_query_callbacks {
using Map = folly::F14FastMap<int, long>;
Map* hasher_target = nullptr;
Map* allocation_target = nullptr;
Map* move_target = nullptr;
struct Key {};
} // namespace f14_query_callbacks

// folly lets the program specialize its default hasher; the constructor of a
// map runs the hasher's constructor.
template <>
struct folly::HeterogeneousAccessHash<f14_query_callbacks::Key*> {
  HeterogeneousAccessHash() {
    if (f14_query_callbacks::hasher_target != nullptr) {
      f14_query_callbacks::hasher_target->clear();
    }
  }
  std::size_t operator()(f14_query_callbacks::Key*) const { return 0; }
};

namespace f14_query_callbacks {

int empty_after_hasher_construction_bad() {
  Map target;
  target[1] = 2;
  hasher_target = &target;
  folly::F14FastMap<Key*, long> source;
  hasher_target = nullptr;
  if (target.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// The program may replace the global operator new that the insertion into
// source calls, with one that clears *allocation_target. (Not defined here, as
// this suite analyses its files together.)
int empty_after_allocating_insertion_bad() {
  Map target;
  Map source;
  target[1] = 2;
  allocation_target = &target;
  source[1] = 2;
  allocation_target = nullptr;
  if (target.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// defined elsewhere: clears *move_target
struct ClearOnMove {
  ClearOnMove& operator=(ClearOnMove&& other);
};

int empty_after_move_algorithm_bad() {
  Map map;
  map[1] = 2;
  move_target = &map;
  ClearOnMove source[1], destination[1];
  std::move(source, source + 1, destination);
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int empty_after_move_backward_bad() {
  Map map;
  map[1] = 2;
  move_target = &map;
  ClearOnMove source[1], destination[1];
  std::move_backward(source, source + 1, destination + 1);
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

} // namespace f14_query_callbacks
