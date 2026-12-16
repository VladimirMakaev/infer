/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <cstdlib>
#include <memory>
#include <new>
#include <utility>

// Unlike f14_queries.cpp, the queries, clear() and erase() have bodies, as in a
// translated folly header. They use a size member that the models of the map
// do not maintain.
namespace folly {
template <class Key, class = void>
struct HeterogeneousAccessHash {};
template <class Key, class = void>
struct HeterogeneousAccessEqualTo {};
namespace f14 {
namespace detail {
template <class Key, class Value>
struct F14BasicMap {
  std::size_t size_;
  Value& operator[](const Key&);
  std::size_t size() const { return size_; }
  bool empty() const { return size_ == 0; }
  void clear() { size_ = 0; }
  std::size_t erase(const Key&) {
    if (size_ > 0) {
      size_--;
      return 1;
    }
    return 0;
  }
};
} // namespace detail
} // namespace f14

template <class Key,
          class Value,
          class Hash = HeterogeneousAccessHash<Key>,
          class Equal = HeterogeneousAccessEqualTo<Key>,
          class Allocator = std::allocator<std::pair<const Key, Value>>>
struct F14FastMap : f14::detail::F14BasicMap<Key, Value> {
  F14FastMap();
  ~F14FastMap();
};
} // namespace folly

namespace f14_query_bodies {

using Map = folly::F14FastMap<int, short>;

int empty_after_insertion_ok() {
  Map map;
  map[1] = 2;
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int size_after_insertion_ok() {
  Map map;
  map[1] = 2;
  if (map.size() == 0) {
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

using MapBase = folly::f14::detail::F14BasicMap<int, short>;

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

// The body of erase() does not tell the models that the map may be empty.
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

// empty() and size() read the same member.
int nonempty_map_with_zero_size_ok() {
  Map map;
  map[1] = 2;
  if (!map.empty() && map.size() == 0) {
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
  if (map.size() != n) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// The queries read the map, also when its storage is freed.
std::size_t size_after_free_bad() {
  void* storage = std::malloc(sizeof(Map));
  if (storage == nullptr) {
    return 0;
  }
  auto* map = new (storage) Map;
  std::free(storage);
  return map->size();
}

bool empty_after_free_bad() {
  void* storage = std::malloc(sizeof(Map));
  if (storage == nullptr) {
    return false;
  }
  auto* map = new (storage) Map;
  std::free(storage);
  return map->empty();
}

std::size_t size_of_live_map_ok() {
  Map map;
  return map.size();
}

// The emptiness of a map the procedure is given is read by the body, from the
// caller's map, so the dereference is reported only where the caller's map is
// known to be empty.
int given_map_empty_latent(Map& map) {
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

} // namespace f14_query_bodies
