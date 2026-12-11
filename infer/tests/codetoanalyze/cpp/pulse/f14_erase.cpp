/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <cstdint>
#include <functional>
#include <memory>
#include <type_traits>
#include <utility>

// A declaration-only skeleton of folly's F14 maps with folly's template
// parameters: the erase model needs the default allocator.
namespace folly {
namespace f14::detail {
template <typename ValuePtr>
struct ValueContainerIterator {
  using pointee = typename std::pointer_traits<ValuePtr>::element_type;
  using pointer = ValuePtr;
  using reference = pointee&;

  // Declared, so that no copy is defined both here and in
  // reference_stability.cpp, whose skeleton has the same iterators.
  ValueContainerIterator(ValueContainerIterator const&);
  ValueContainerIterator& operator=(ValueContainerIterator const&);

  reference operator*() const;
  pointer operator->() const;
  ValueContainerIterator& operator++();
  ValueContainerIterator operator++(int);
  friend bool operator==(ValueContainerIterator const& lhs,
                         ValueContainerIterator const& rhs);
  friend bool operator!=(ValueContainerIterator const& lhs,
                         ValueContainerIterator const& rhs);
};

template <typename ValuePtr>
struct VectorContainerIterator {
  using pointee = typename std::pointer_traits<ValuePtr>::element_type;
  using pointer = ValuePtr;
  using reference = pointee&;

  VectorContainerIterator(VectorContainerIterator const&);
  VectorContainerIterator& operator=(VectorContainerIterator const&);

  reference operator*() const;
  pointer operator->() const;
  VectorContainerIterator& operator++();
  friend bool operator==(VectorContainerIterator const& lhs,
                         VectorContainerIterator const& rhs);
  friend bool operator!=(VectorContainerIterator const& lhs,
                         VectorContainerIterator const& rhs);
};

template <typename Key, typename Mapped, typename Iter, typename ConstIter>
struct F14BasicMap {
  using key_type = Key;
  using mapped_type = Mapped;
  using value_type = std::pair<const Key, Mapped>;
  using size_type = std::size_t;
  using iterator = Iter;
  using const_iterator = ConstIter;

  F14BasicMap() noexcept;
  F14BasicMap(F14BasicMap const& rhs);
  F14BasicMap(F14BasicMap&& rhs);
  F14BasicMap& operator=(F14BasicMap const&);
  F14BasicMap& operator=(F14BasicMap&&);

  iterator begin() noexcept;
  const_iterator cbegin() const noexcept;
  iterator end() noexcept;
  const_iterator cend() const noexcept;

  void clear() noexcept;

  template <typename... Args>
  std::pair<iterator, bool> emplace(Args&&... args);

  iterator erase(const_iterator pos);
  iterator erase(iterator pos);
  iterator erase(const_iterator first, const_iterator last);
  size_type erase(key_type const& key);
  template <typename K>
  size_type erase(K const& key); // heterogeneous

  template <typename BeforeDestroy>
  iterator eraseInto(iterator pos, BeforeDestroy&& beforeDestroy);

  mapped_type& at(key_type const& key);
  template <typename K>
  mapped_type& at(K const& key); // heterogeneous

  mapped_type& operator[](key_type const& key);
  mapped_type& operator[](key_type&& key);

  iterator find(key_type const& key);
};

template <typename Key, typename Mapped>
class F14VectorMapImpl
    : public F14BasicMap<
          Key,
          Mapped,
          VectorContainerIterator<std::pair<Key const, Mapped>*>,
          VectorContainerIterator<std::pair<Key const, Mapped> const*>> {
  using Super =
      F14BasicMap<Key,
                  Mapped,
                  VectorContainerIterator<std::pair<Key const, Mapped>*>,
                  VectorContainerIterator<std::pair<Key const, Mapped> const*>>;
  using Super::Super;

 public: // vector storage declares its own erase, hiding the base's
  typename Super::iterator erase(typename Super::const_iterator pos);
  typename Super::iterator erase(typename Super::iterator pos);
  std::size_t erase(Key const& key);
};

template <typename Key, typename Mapped>
using ValueBase = F14BasicMap<
    Key,
    Mapped,
    ValueContainerIterator<std::pair<Key const, Mapped>*>,
    ValueContainerIterator<std::pair<Key const, Mapped> const*>>;
} // namespace f14::detail

template <typename Key,
          typename Mapped,
          typename Hasher = std::hash<Key>,
          typename KeyEqual = std::equal_to<Key>,
          typename Alloc = std::allocator<std::pair<Key const, Mapped>>>
struct F14ValueMap : public f14::detail::ValueBase<Key, Mapped> {};

template <typename Key,
          typename Mapped,
          typename Hasher = std::hash<Key>,
          typename KeyEqual = std::equal_to<Key>,
          typename Alloc = std::allocator<std::pair<Key const, Mapped>>>
struct F14VectorMap : public f14::detail::F14VectorMapImpl<Key, Mapped> {
  using f14::detail::F14VectorMapImpl<Key, Mapped>::F14VectorMapImpl;
};

template <typename Key,
          typename Mapped,
          typename Hasher = std::hash<Key>,
          typename KeyEqual = std::equal_to<Key>,
          typename Alloc = std::allocator<std::pair<Key const, Mapped>>>
struct F14FastMap
    : public std::conditional<
          sizeof(std::pair<Key const, Mapped>) < 24,
          F14ValueMap<Key, Mapped, Hasher, KeyEqual, Alloc>,
          f14::detail::F14VectorMapImpl<Key, Mapped>>::type {
  using Super = typename std::conditional<
      sizeof(std::pair<Key const, Mapped>) < 24,
      F14ValueMap<Key, Mapped, Hasher, KeyEqual, Alloc>,
      f14::detail::F14VectorMapImpl<Key, Mapped>>::type;
  using Super::Super;
};

// Not modelled.
template <typename Key,
          typename Mapped,
          typename Hasher = std::hash<Key>,
          typename KeyEqual = std::equal_to<Key>,
          typename Alloc = std::allocator<std::pair<Key const, Mapped>>>
struct F14NodeMap : public f14::detail::ValueBase<Key, Mapped> {};
} // namespace folly

// sizeof(std::pair<const BigPoint, T>) >= 24.
struct BigPoint {
  std::uint64_t x, y, z;
  friend bool operator==(const BigPoint& a, const BigPoint& b);
};

namespace f14_erase {
using Map = folly::F14FastMap<int, int>;

int erase_iterator_then_deref_bad() {
  Map m;
  m[1] = 7;
  auto it = m.begin();
  m.erase(it);
  return it->second;
}

// A key is identified by the variable holding it, unchanged in between.
int erase_key_then_reference_bad() {
  Map m;
  int key = 1;
  int& r = m[key];
  m.erase(key);
  return r;
}

int erase_key_then_found_iterator_bad() {
  Map m;
  int key = 1;
  m[key] = 7;
  auto it = m.find(key);
  m.erase(key);
  return it->second;
}

int erase_found_iterator_then_reference_bad() {
  Map m;
  int key = 1;
  m[key] = 7;
  const int& r = m.at(key);
  m.erase(m.find(key));
  return r;
}

int reference_through_iterator_then_erase_bad() {
  Map m;
  int key = 1;
  m[key] = 7;
  auto it = m.find(key);
  int& v = it->second;
  m.erase(it);
  return v;
}

int erase_same_symbolic_key_bad(int key) {
  Map m;
  int& r = m[key];
  m.erase(key);
  return r;
}

int erase_parameter_map_key_reference_bad(Map& m, int key) {
  int& r = m[key];
  m.erase(key);
  return r;
}

// Equal values do not prove equal keys: an integral cast of a symbolic value is
// the identity in Pulse.
int FN_erase_equal_symbolic_key_bad(int key, int other) {
  if (key != other) {
    return 0;
  }
  Map m;
  int& r = m[key];
  m.erase(other);
  return r;
}

int FN_erase_literal_key_reference_bad() {
  Map m;
  int& r = m[1];
  m.erase(1);
  return r;
}

// key names 256 and narrowed names 0, but Pulse gives them one value.
int narrowed_key_reference_ok(int key) {
  int narrowed = static_cast<unsigned char>(key);
  if (key != 256) {
    return 0;
  }
  Map m;
  m[0] = 7;
  m[256] = 31;
  const int& r = m.at(narrowed);
  m.erase(key);
  return r;
}

int null_after_narrowed_key_reference_bad(int key) {
  int narrowed = static_cast<unsigned char>(key);
  if (key != 256) {
    return 0;
  }
  Map m;
  m[0] = 7;
  m[256] = 31;
  const int& r = m.at(narrowed);
  m.erase(key);
  int got = r;
  int* p = nullptr;
  return got + *p;
}

int erase_changed_key_reference_ok(int key) {
  Map m;
  m[key] = 7;
  m[key + 1] = 8;
  int& r = m[key];
  key = key + 1;
  m.erase(key);
  return r;
}

int erase_parameter_map_iterator_bad(Map& m, int key) {
  auto it = m.find(key);
  m.erase(it);
  return it->second;
}

int erase_checked_iterator_bad(Map& m, int key) {
  auto it = m.find(key);
  if (it != m.end()) {
    m.erase(it);
    return it->second;
  }
  return 0;
}

int erase_const_iterator_bad(Map& m) {
  Map::const_iterator it = m.cbegin();
  m.erase(it);
  return it->second;
}

int erase_emplaced_iterator_bad(Map& m) {
  auto result = m.emplace(1, 7);
  m.erase(result.first);
  return result.first->second;
}

int erase_value_map_iterator_bad() {
  folly::F14ValueMap<int, int> m;
  m[1] = 7;
  auto it = m.begin();
  m.erase(it);
  return it->second;
}

int erase_vector_map_iterator_bad() {
  folly::F14VectorMap<int, int> m;
  m[1] = 7;
  auto it = m.begin();
  m.erase(it);
  return it->second;
}

int erase_vector_map_key_reference_bad() {
  folly::F14VectorMap<int, int> m;
  int key = 1;
  int& r = m[key];
  m.erase(key);
  return r;
}

// The underlying map is an F14VectorMap.
long double erase_big_fast_map_iterator_bad(
    folly::F14FastMap<long double, long double>& m, long double key) {
  auto it = m.find(key);
  m.erase(it);
  return it->second;
}

// Erase is modelled for arithmetic and enumeration keys and mapped values.
enum class Color { Red, Green };

int erase_enum_map_iterator_bad() {
  folly::F14FastMap<Color, Color> m;
  m[Color::Red] = Color::Green;
  auto it = m.begin();
  m.erase(it);
  return static_cast<int>(it->second);
}

double erase_double_value_key_reference_bad() {
  folly::F14ValueMap<int, double> m;
  int key = 1;
  double& r = m[key];
  m.erase(key);
  return r;
}

// Later invalidations of the map are still reported after an erase.
int clear_after_erase_bad() {
  Map m;
  m[1] = 7;
  m[2] = 8;
  m.erase(2);
  auto it = m.begin();
  m.clear();
  return it->second;
}

int erase_other_key_reference_ok() {
  Map m;
  m[1] = 7;
  const int& r = m.at(1);
  m.erase(2);
  return r;
}

int erase_other_symbolic_key_reference_ok(int key, int other) {
  if (key == other) {
    return 0;
  }
  Map m;
  int& r = m[key];
  m.erase(other);
  return r;
}

int erase_other_found_iterator_reference_ok() {
  Map m;
  m[1] = 7;
  m[2] = 8;
  const int& r = m.at(1);
  m.erase(m.find(2));
  return r;
}

int other_iterator_after_erase_ok() {
  Map m;
  m[1] = 7;
  m[2] = 8;
  auto a = m.find(1);
  auto b = m.find(2);
  m.erase(b);
  return a->second;
}

void erase_found(Map& m, int key) { m.erase(m.find(key)); }

int caller_iterator_after_callee_erase_ok() {
  Map m;
  m[1] = 7;
  m[2] = 8;
  auto it = m.find(1);
  erase_found(m, 2);
  return it->second;
}

// A heterogeneous lookup goes through the map's hasher and equality, which may
// resolve the key to another stored key: its value identifies no element.
int heterogeneous_erase_other_key_ok() {
  Map m;
  m[-1] = 8;
  m[1] = 7;
  const int& r = m.at(1);
  m.erase(1L);
  return r;
}

int heterogeneous_lookup_then_erase_ok() {
  Map m;
  m[-1] = 8;
  m[1] = 7;
  const int& r = m.at(1L);
  m.erase(1);
  return r;
}

// An iterator of another map, used as a key here.
int erase_other_map_iterator_key_ok(Map& source) {
  auto key = source.find(1);
  folly::F14ValueMap<Map::iterator, int> index;
  index[key] = 3;
  index.erase(key);
  return key->second;
}

int erased_iterator_copy_bad() {
  Map m;
  m[1] = 7;
  m[2] = 8;
  auto it = m.find(1);
  auto copy = it;
  m.erase(it);
  return copy->second;
}

// Every handout named key 1, so all are invalid.
int erase_one_of_same_key_iterators_bad() {
  Map m;
  int key = 1;
  m[key] = 7;
  auto a = m.find(key);
  auto b = m.find(key);
  m.erase(a);
  return b->second;
}

// A heterogeneous erase taking another map's iterator as its key returns a
// count: the erase of an unknown key.
int erase_foreign_iterator_key_ok(folly::F14VectorMap<int, int>& source) {
  auto it = source.find(7);
  Map m;
  m[7] = 1;
  m.erase(it);
  return it->second;
}

int erase_twice_bad() {
  Map m;
  m[1] = 7;
  m[2] = 8;
  auto it = m.find(1);
  m.erase(it);
  m.erase(it);
  return 0;
}

// The other iterator stays valid, so the null dereference after it is reached.
int null_after_other_iterator_bad() {
  Map m;
  m[1] = 7;
  m[2] = 8;
  auto a = m.find(1);
  auto b = m.find(2);
  m.erase(a);
  int value = b->second;
  int* p = nullptr;
  return value + *p;
}

int erase_returned_iterator_ok() {
  Map m;
  m[1] = 7;
  m[2] = 8;
  auto it = m.erase(m.begin());
  return it == m.end() ? 0 : it->second;
}

int erase_in_loop_ok(Map& m) {
  int sum = 0;
  for (auto it = m.begin(); it != m.end();) {
    if (it->second == 0) {
      it = m.erase(it);
    } else {
      sum += it->second;
      ++it;
    }
  }
  return sum;
}

int lookup_after_erase_ok() {
  Map m;
  m[1] = 7;
  m[2] = 8;
  m.erase(1);
  return m.at(2);
}

int copy_before_erase_ok() {
  Map m;
  m[1] = 7;
  auto it = m.begin();
  int v = it->second;
  m.erase(it);
  return v;
}

// The usual erase loops: erase(it++), and erase(it) once a copy moved on.
int erase_postincrement_ok() {
  Map m;
  m[1] = 7;
  m[2] = 8;
  auto it = m.begin();
  m.erase(it++);
  return it == m.end() ? 0 : it->second;
}

int erase_saved_next_ok() {
  Map m;
  m[1] = 7;
  m[2] = 8;
  auto it = m.begin();
  auto next = it;
  ++next;
  m.erase(it);
  return next == m.end() ? 0 : next->second;
}

// A copy keeps its own elements: erase from the source still invalidates the
// source's references.
int erase_key_after_copy_bad() {
  Map m;
  int key = 1;
  int& r = m[key];
  Map copy(m);
  m.erase(key);
  return r;
}

// After a move the elements belong to the map moved to: an erase from the
// moved-from map names none of them.
int erase_key_after_move_construction_ok() {
  Map m;
  int key = 1;
  int& r = m[key];
  Map moved(std::move(m));
  m.erase(key);
  return r;
}

int erase_key_after_move_assignment_ok() {
  Map m;
  int key = 1;
  int& r = m[key];
  Map moved;
  moved = std::move(m);
  m.erase(key);
  return r;
}

// Other entries may run code or free memory when erased, and another allocator
// may do anything: those maps keep the analysis of the erase call.
struct Point {
  int x, y;
};

template <typename T>
struct ArenaAllocator {
  using value_type = T;
  T* allocate(std::size_t n);
  void deallocate(T* p, std::size_t n);
};

int FN_erase_pointer_value_iterator_bad(int* p) {
  folly::F14FastMap<int, int*> m;
  m[1] = p;
  auto it = m.begin();
  m.erase(it);
  return *it->second;
}

int FN_erase_struct_value_iterator_bad() {
  folly::F14FastMap<int, Point> m;
  m[1] = {2, 3};
  auto it = m.begin();
  m.erase(it);
  return it->second.x;
}

int FN_erase_struct_key_iterator_bad(folly::F14FastMap<BigPoint, int>& m) {
  auto it = m.find({1, 2, 3});
  m.erase(it);
  return it->second;
}

int FN_erase_custom_allocator_iterator_bad() {
  folly::F14FastMap<int,
                    int,
                    std::hash<int>,
                    std::equal_to<int>,
                    ArenaAllocator<std::pair<const int, int>>>
      m;
  m[1] = 7;
  auto it = m.begin();
  m.erase(it);
  return it->second;
}

// An iterator the caller passed carries no token.
int FN_erase_parameter_iterator_bad(Map& m, Map::iterator it) {
  m.erase(it);
  return it->second;
}

// Another handout of the erased element, when handouts were mixed.
int FN_other_handout_of_erased_element_bad() {
  Map m;
  m[1] = 7;
  m[2] = 8;
  auto a = m.find(1);
  auto b = m.find(1);
  m.erase(a);
  return b->second;
}

// References share the field cells of the pair: they are invalidated only when
// every handout named the erased element.
int FN_reference_after_mixed_handouts_then_erase_bad() {
  Map m;
  m[1] = 7;
  m[2] = 8;
  auto it = m.find(1);
  int& v = it->second;
  m.erase(it);
  return v;
}

// What the caller handed out of the map is unknown.
int FN_parameter_map_reference_then_erase_bad(Map& m, int key) {
  const int& r = m.at(key);
  m.erase(key);
  return r;
}

// An unknown call on the map forgets what was handed out.
int FN_reference_after_unknown_call_then_erase_bad() {
  Map m;
  m[1] = 7;
  auto it = m.find(1);
  if (it == m.end()) {
    return 0;
  }
  int& v = it->second;
  m.erase(it);
  return v;
}

// Vector storage moves its last element into the erased slot.
int FN_vector_erase_moves_last_reference_bad() {
  folly::F14VectorMap<int, int> m;
  m[2] = 8;
  m[1] = 7;
  const int& r = m.at(1);
  m.erase(2);
  return r;
}

// eraseInto, range erase and F14NodeMap are not modelled.
struct BeforeDestroy {
  void operator()(int&&, int&&) const;
};

int FN_erase_into_iterator_bad() {
  Map m;
  m[1] = 7;
  auto it = m.find(1);
  m.eraseInto(it, BeforeDestroy{});
  return it->second;
}

int FN_range_erase_reference_bad() {
  Map m;
  m[1] = 7;
  const int& r = m.at(1);
  m.erase(m.cbegin(), m.cend());
  return r;
}

int FN_node_map_erase_iterator_bad() {
  folly::F14NodeMap<int, int> m;
  m[1] = 7;
  auto it = m.begin();
  m.erase(it);
  return it->second;
}
} // namespace f14_erase
