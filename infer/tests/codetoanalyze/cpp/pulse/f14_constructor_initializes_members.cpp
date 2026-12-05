/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The F14 map models represent a map by backing fields of their own and run in
// place of its constructors, whose bodies below never execute. A real map's
// constructor always initialises the members of its table, so reading them --
// as the frontend's field-by-field copy of a ?: branch temporary does -- is not
// a read of an uninitialized value. The stand-ins have the real layout: the
// table derives from a policy that stores the user's hasher by value, its
// pointers come from the allocator, and its size sits in nested records.
namespace folly {
// A pointer class an allocator may provide. Declared in folly, it is still not
// the table's: its constructor from nullptr leaves a member unset.
template <class T>
struct LocalPointer {
  template <class U>
  using rebind = LocalPointer<U>;
  T* raw;
  unsigned status;
  LocalPointer(T* p) : raw(p) {} // NOLINT: converting
};

namespace f14 {
namespace detail {
template <class Ptr, class T>
struct RebindPointer {
  typedef typename Ptr::template rebind<T> type;
};

template <class U, class T>
struct RebindPointer<U*, T> {
  typedef T* type;
};

template <char Tag, class T>
struct ObjectHolder {
  T value_;
};

struct F14ChunkHeader {};

template <class Hasher, class Alloc>
struct VectorContainerPolicy : ObjectHolder<'H', Hasher> {
  typename Alloc::pointer values_{nullptr};
};

struct UnpackedSizeAndChunkShift {
  unsigned long size_ = 0;
  unsigned char chunkShift_ = 0;
};

struct SizeAndChunkShiftAndPackedBegin {
  UnpackedSizeAndChunkShift sizeAndChunkShift_;
};

template <class Policy, class Alloc>
struct F14Table : Policy {
  typename RebindPointer<typename Alloc::pointer, F14ChunkHeader>::type chunks_{
      nullptr};
  SizeAndChunkShiftAndPackedBegin sizeAndChunkShiftAndPackedBegin_;
};

struct DefaultHasher {
  unsigned long operator()(long key) const { return key; }
};

struct DefaultAlloc {
  typedef char* pointer;
};
} // namespace detail
} // namespace f14

template <class Key, class Value>
class F14FastMap {
 public:
  F14FastMap() {}
  F14FastMap(F14FastMap&& other) : table_(other.table_) {}
  F14FastMap(const F14FastMap& other) : table_(other.table_) {}
  ~F14FastMap() {}
  f14::detail::F14Table<
      f14::detail::VectorContainerPolicy<f14::detail::DefaultHasher,
                                         f14::detail::DefaultAlloc>,
      f14::detail::DefaultAlloc>
      table_;
};

template <class Key,
          class Value,
          class Hasher,
          class Alloc = f14::detail::DefaultAlloc>
class F14VectorMap {
 public:
  F14VectorMap() {}
  F14VectorMap(F14VectorMap&& other) : table_(other.table_) {}
  F14VectorMap(const F14VectorMap& other) : table_(other.table_) {}
  ~F14VectorMap() {}
  const Hasher& hasher() const { return table_.value_; }
  f14::detail::F14Table<f14::detail::VectorContainerPolicy<Hasher, Alloc>,
                        Alloc>
      table_;
};
} // namespace folly

namespace f14_constructor_initializes_members {

typedef folly::F14FastMap<long, const char*> Map;

Map make_map() {
  Map map;
  return map;
}

int consume_map(Map map);

int conditional_map_argument_ok(bool c) {
  return consume_map(c ? make_map() : make_map());
}

int map_argument_ok() { return consume_map(make_map()); }

// The same layout without a model: its constructors run and initialise every
// member.
struct PlainMap {
  PlainMap() : chunks_(nullptr), values_(nullptr), size_(0) {}
  PlainMap(PlainMap&& other)
      : chunks_(other.chunks_), values_(other.values_), size_(other.size_) {}
  ~PlainMap() {}
  void* chunks_;
  void* values_;
  unsigned long size_;
};

PlainMap make_plain_map() {
  PlainMap map;
  return map;
}

int consume_plain_map(PlainMap map);

int conditional_plain_map_argument_ok(bool c) {
  return consume_plain_map(c ? make_plain_map() : make_plain_map());
}

// A class without a model whose constructor leaves a member unset is still
// reported.
struct Partial {
  int set;
  int unset;
  Partial() : set(1) {}
  ~Partial() {}
};

int read_unset(Partial p) { return p.unset; }

int conditional_unset_member_bad(bool c) {
  return read_unset(c ? Partial() : Partial());
}

// The map's constructors initialise its table, not the user's hasher: a member
// that the hasher's constructor leaves unset is still reported, also after the
// map is copied.
struct SaltedHash {
  unsigned long seed;
  unsigned long salt;
  SaltedHash() : seed(1) {}
  unsigned long operator()(long key) const { return key ^ salt; }
};

typedef folly::F14VectorMap<long, const char*, SaltedHash> SaltedMap;

SaltedMap make_salted_map() {
  SaltedMap map;
  return map;
}

int table_member_initialized_ok() {
  return make_salted_map().table_.chunks_ ? 1 : 0;
}

unsigned long nested_size_initialized_ok() {
  return make_salted_map()
      .table_.sizeAndChunkShiftAndPackedBegin_.sizeAndChunkShift_.size_;
}

unsigned long hasher_member_unset_bad() {
  SaltedMap map = make_salted_map();
  return map.hasher().salt;
}

SaltedMap emptied_copy(const SaltedMap& source) {
  SaltedMap copy(source);
  copy.table_.chunks_ = nullptr;
  return copy;
}

unsigned long hasher_member_unset_after_copy_bad() {
  SaltedMap map = make_salted_map();
  return emptied_copy(map).hasher().salt;
}

// The table's pointers come from the allocator: when they are a class, the
// map's constructors do not initialise its members, so an unset one is still
// reported.
struct LocalAlloc {
  typedef folly::LocalPointer<char> pointer;
};

typedef folly::F14VectorMap<long,
                            const char*,
                            folly::f14::detail::DefaultHasher,
                            LocalAlloc>
    LocalMap;

LocalMap make_local_map() {
  LocalMap map;
  return map;
}

unsigned allocator_pointer_chunks_status_bad() {
  return make_local_map().table_.chunks_.status;
}

unsigned allocator_pointer_values_status_bad() {
  return make_local_map().table_.values_.status;
}

} // namespace f14_constructor_initializes_members
