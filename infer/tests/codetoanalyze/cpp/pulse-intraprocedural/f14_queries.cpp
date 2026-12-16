/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <memory>
#include <utility>

// The queries have bodies, as in a translated folly header, but every call is
// skipped in this setting.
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

namespace f14_queries {

using Map = folly::F14FastMap<int, short>;

int empty_map_is_empty_bad() {
  Map map;
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int empty_after_insertion_ok() {
  Map map;
  map[1] = 2;
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// The query is skipped like any other call.
int given_map_empty_bad(Map& map) {
  if (map.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

} // namespace f14_queries
