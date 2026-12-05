/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The F14 map models represent a map by backing fields of their own and run in
// place of its constructors, whose bodies below never execute. A real map's
// constructor always initialises the map's members, so reading them -- as the
// frontend's field-by-field copy of a ?: branch temporary does -- is not a read
// of an uninitialized value.
namespace folly {
template <class Key, class Value>
class F14FastMap {
 public:
  F14FastMap() : chunks_(nullptr), values_(nullptr), size_(0) {}
  F14FastMap(F14FastMap&& other)
      : chunks_(other.chunks_), values_(other.values_), size_(other.size_) {}
  F14FastMap(const F14FastMap& other)
      : chunks_(other.chunks_), values_(other.values_), size_(other.size_) {}
  ~F14FastMap() {}
  void* chunks_;
  void* values_;
  unsigned long size_;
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

} // namespace f14_constructor_initializes_members
