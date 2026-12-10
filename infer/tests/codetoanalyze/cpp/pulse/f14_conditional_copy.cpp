/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <memory>
#include <utility>

// The F14 map constructor model represents a map by a model field. If it does
// not also mark the map's own members initialized, they keep the uninitialized
// marking that the enclosing object's declaration gave them. A read outside
// the models then sees them as uninitialized. One such read is the frontend's
// field-by-field copy of a `?:` branch temporary into the conditional's result,
// for example when a class with F14 map members is passed by value from
// `p != nullptr ? *p : T()`.
// The member-wise copy itself is the frontend's.
//
// This skeleton keeps folly's storage layout, reduced to the members that copy
// reads: the map holds an F14Table `table_`, which holds the chunk pointer and
// derives from its policy, which holds the value array and, by value, the
// hasher the map was given. The constructors are declared only, so the model
// runs, not a surrogate body.
namespace folly {
template <class Key, class = void>
struct HeterogeneousAccessHash {};
template <class Key, class = void>
struct HeterogeneousAccessEqualTo {};

namespace f14 {
namespace detail {
struct Chunk;

template <char Tag, class T>
struct ObjectHolder {
  T value_;
};

template <class Value, class Hash>
struct VectorContainerPolicy : ObjectHolder<'H', Hash> {
  Value* values_{nullptr};
};

template <class Policy>
struct F14Table : Policy {
  Chunk* chunks_{nullptr};
  std::size_t size_{0};
};

template <class Key, class Value, class Hash>
struct F14BasicMap {
  F14Table<VectorContainerPolicy<std::pair<const Key, Value>, Hash>> table_;
};
} // namespace detail
} // namespace f14

template <class Key,
          class Value,
          class Hash = HeterogeneousAccessHash<Key>,
          class Equal = HeterogeneousAccessEqualTo<Key>,
          class Allocator = std::allocator<std::pair<const Key, Value>>>
struct F14FastMap : f14::detail::F14BasicMap<Key, Value, Hash> {
  F14FastMap();
  F14FastMap(const F14FastMap&);
  F14FastMap(F14FastMap&&);
  ~F14FastMap();
};

template <class Key,
          class Value,
          class Hash = HeterogeneousAccessHash<Key>,
          class Equal = HeterogeneousAccessEqualTo<Key>,
          class Allocator = std::allocator<std::pair<const Key, Value>>>
struct F14ValueMap : f14::detail::F14BasicMap<Key, Value, Hash> {
  F14ValueMap();
  F14ValueMap(const F14ValueMap&);
  ~F14ValueMap();
};

template <class Key,
          class Value,
          class Hash = HeterogeneousAccessHash<Key>,
          class Equal = HeterogeneousAccessEqualTo<Key>,
          class Allocator = std::allocator<std::pair<const Key, Value>>>
struct F14VectorMap : f14::detail::F14BasicMap<Key, Value, Hash> {
  F14VectorMap();
  F14VectorMap(const F14VectorMap&);
  ~F14VectorMap();
};
} // namespace folly

namespace f14_conditional_copy {

struct Entry {
  int id;
  int weight;
  int rank;
};

using Map = folly::F14FastMap<int, Entry>;

// A class with two F14 map members and a defaulted default constructor.
class TwoMaps {
 public:
  TwoMaps() = default;
  Map first;
  Map second;
};

void sink_two_maps(TwoMaps maps);

// The copy branch copies *p with the implicit copy constructor, which runs the
// F14 copy constructor model on each map, and the frontend then copies that
// temporary field by field. Every member it reads was initialized.
void two_maps_conditional_copy_by_value_ok(const TwoMaps* p) {
  sink_two_maps(p != nullptr ? *p : TwoMaps());
}

// The same with the move constructor model.
void two_maps_conditional_move_by_value_ok(bool c, TwoMaps* p) {
  sink_two_maps(c ? std::move(*p) : TwoMaps());
}

struct ValueAndVectorMaps {
  folly::F14ValueMap<int, Entry> values;
  folly::F14VectorMap<int, Entry> vectors;
};

void sink_value_and_vector_maps(ValueAndVectorMaps maps);

// The other two modelled map classes.
void value_and_vector_maps_conditional_copy_by_value_ok(
    bool c, const ValueAndVectorMaps* p) {
  sink_value_and_vector_maps(c ? *p : ValueAndVectorMaps());
}

struct MapAndCount {
  Map map;
  int count; // never written: default-initialization leaves it indeterminate
};

// Reads the count of its own copy, then resets it.
int take_count(MapAndCount m) {
  const int count = m.count;
  m.count = 0;
  return count;
}

// Control, in the same shape: `count` is really uninitialized, and take_count
// reads it, so this must still report. The constructor model marks only the
// map's own members initialized, not a sibling.
int uninitialized_member_conditional_copy_bad() {
  MapAndCount local;
  const MapAndCount* p = &local;
  return take_count(p != nullptr ? *p : MapAndCount());
}

// Control: the sibling read directly, without a copy.
int uninitialized_sibling_of_map_read_bad() {
  MapAndCount local;
  return local.count;
}

// A hasher with state that its own constructors leave unwritten.
struct SaltedHash {
  unsigned seed;
  unsigned salt;
  SaltedHash() : seed(1) {}
  SaltedHash(const SaltedHash& other) : seed(other.seed) {}
};

struct TwoSaltedMaps {
  folly::F14FastMap<int, Entry, SaltedHash> first;
  folly::F14FastMap<int, Entry, SaltedHash> second;
};

// Control: the map stores the caller's hasher by value, but the hasher's own
// constructor builds it and leaves `salt` unwritten. The constructor model
// marks only F14's own members initialized, so this read must still report.
unsigned caller_hasher_state_read_bad() {
  TwoSaltedMaps maps;
  return maps.first.table_.value_.salt;
}

} // namespace f14_conditional_copy

// The same kind of hasher, declared in folly's own F14 namespace: it is still
// the caller's type, held in the map's ObjectHolder like any other.
namespace folly {
namespace f14 {
namespace detail {
struct CallerSaltedHash {
  unsigned seed;
  unsigned salt;
  CallerSaltedHash() : seed(1) {}
  CallerSaltedHash(const CallerSaltedHash& other) : seed(other.seed) {}
};
} // namespace detail
} // namespace f14
} // namespace folly

namespace f14_conditional_copy {

struct TwoLibraryNamespaceSaltedMaps {
  folly::F14FastMap<int, Entry, folly::f14::detail::CallerSaltedHash> first;
  folly::F14FastMap<int, Entry, folly::f14::detail::CallerSaltedHash> second;
};

// Control: where the hasher's type is declared does not make it F14 storage,
// so this read must still report.
unsigned caller_hasher_in_library_namespace_read_bad() {
  TwoLibraryNamespaceSaltedMaps maps;
  return maps.first.table_.value_.salt;
}

} // namespace f14_conditional_copy
