/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <deque>
#include <iterator>
#include <list>
#include <map>
#include <memory>
#include <set>
#include <unordered_map>
#include <unordered_set>
#include <utility>

namespace container_size_validity {

// The modifiers and constructors of each container of a modelled kind that can
// add an element, whether they have a model or not, with the default allocator;
// the C++17 ones are in cpp/pulse-17/container_size_validity_17.cpp and the
// allocator-extended move is at the end. Each operation is applied in a callee
// to a container it receives, before the callee reads through a null pointer
// when the container is not empty; the caller passes an empty container, which
// the operation fills, so the read is reported unless the operation leaves the
// model's size trusted to be 0: a model keeping the size exact never does, and
// a call without a model makes the size untrusted. A constructed container is
// checked on the destination. Only a container known to be empty, default-
// constructed, cleared or moved from, makes the read infeasible (the _ok
// cases).

template <typename C>
int read_if_not_empty(C& c, int* p) {
  auto it = c.begin();
  if (it != c.end()) {
    return *p;
  }
  return 0;
}

// C is the container, V one value of it
#define EMPTY_CASES(NAME, C, V)           \
  int NAME##_default_ok() {               \
    C c;                                  \
    return read_if_not_empty(c, nullptr); \
  }                                       \
  int NAME##_cleared_ok() {               \
    C c{V};                               \
    c.clear();                            \
    return read_if_not_empty(c, nullptr); \
  }

// an operation on c, in a callee given c and a non-empty other of the same type
#define ADD_CASE(NAME, OP, C, V)            \
  int NAME(C& c, C& other, int* p) {        \
    OP;                                     \
    return read_if_not_empty(c, p);         \
  }                                         \
  int NAME##_bad() {                        \
    C other{V};                             \
    C c;                                    \
    return NAME(c, other, nullptr);         \
  }

// a construction of c, in a callee given a non-empty other of the same type
#define CONSTRUCT_CASE(NAME, DECL, C, V)    \
  int NAME(C& other, int* p) {              \
    DECL;                                   \
    return read_if_not_empty(c, p);         \
  }                                         \
  int NAME##_bad() {                        \
    C other{V};                             \
    return NAME(other, nullptr);            \
  }

#define WHOLE_CONTAINER_CASES(NAME, C, V)                                 \
  ADD_CASE(NAME##_copy_assign, c = other, C, V)                           \
  ADD_CASE(NAME##_move_assign, c = std::move(other), C, V)                \
  ADD_CASE(NAME##_list_assign, c = {V}, C, V)                             \
  ADD_CASE(NAME##_swap, c.swap(other), C, V)                              \
  ADD_CASE(NAME##_std_swap, std::swap(c, other), C, V)                    \
  ADD_CASE(NAME##_inserter, *std::inserter(c, c.end()) = V, C, V)         \
  CONSTRUCT_CASE(NAME##_copy_construct, C c(other), C, V)                 \
  CONSTRUCT_CASE(NAME##_move_construct, C c(std::move(other)), C, V)      \
  CONSTRUCT_CASE(NAME##_range_construct, C c(other.begin(), other.end()), \
                 C, V)                                                    \
  CONSTRUCT_CASE(NAME##_list_construct, C c{V}, C, V)

#define SEQUENCE_CASES(NAME, C)                                              \
  EMPTY_CASES(NAME, C, 1)                                                    \
  WHOLE_CONTAINER_CASES(NAME, C, 1)                                          \
  ADD_CASE(NAME##_insert, c.insert(c.end(), 1), C, 1)                        \
  ADD_CASE(NAME##_insert_count, c.insert(c.end(), 2, 1), C, 1)               \
  ADD_CASE(NAME##_insert_range,                                              \
           c.insert(c.end(), other.begin(), other.end()), C, 1)              \
  ADD_CASE(NAME##_insert_list, c.insert(c.end(), {1}), C, 1)                 \
  ADD_CASE(NAME##_emplace, c.emplace(c.end(), 1), C, 1)                      \
  ADD_CASE(NAME##_push_back, c.push_back(1), C, 1)                           \
  ADD_CASE(NAME##_push_front, c.push_front(1), C, 1)                         \
  ADD_CASE(NAME##_emplace_back, c.emplace_back(1), C, 1)                     \
  ADD_CASE(NAME##_emplace_front, c.emplace_front(1), C, 1)                   \
  ADD_CASE(NAME##_resize, c.resize(2), C, 1)                                 \
  ADD_CASE(NAME##_resize_value, c.resize(2, 1), C, 1)                        \
  ADD_CASE(NAME##_assign_count, c.assign(2, 1), C, 1)                        \
  ADD_CASE(NAME##_assign_range, c.assign(other.begin(), other.end()), C, 1)  \
  ADD_CASE(NAME##_assign_list, c.assign({1}), C, 1)                          \
  ADD_CASE(NAME##_back_inserter, *std::back_inserter(c) = 1, C, 1)           \
  ADD_CASE(NAME##_front_inserter, *std::front_inserter(c) = 1, C, 1)         \
  CONSTRUCT_CASE(NAME##_count_construct, C c(2, 1), C, 1)

// E is the arguments of emplace
#define ASSOCIATIVE_CASES(NAME, C, V, E)                                     \
  EMPTY_CASES(NAME, C, V)                                                    \
  WHOLE_CONTAINER_CASES(NAME, C, V)                                          \
  ADD_CASE(NAME##_insert, c.insert(V), C, V)                                 \
  ADD_CASE(NAME##_insert_hint, c.insert(c.end(), V), C, V)                   \
  ADD_CASE(NAME##_insert_range, c.insert(other.begin(), other.end()), C, V)  \
  ADD_CASE(NAME##_insert_list, c.insert({V}), C, V)                          \
  ADD_CASE(NAME##_emplace, c.emplace E, C, V)                                \
  ADD_CASE(NAME##_emplace_hint, c.emplace_hint(c.end(), V), C, V)

using IntPair = std::pair<const int, int>;
using Map = std::map<int, int>;
using Multimap = std::multimap<int, int>;
using UnorderedMap = std::unordered_map<int, int>;
using UnorderedMultimap = std::unordered_multimap<int, int>;

SEQUENCE_CASES(deque, std::deque<int>)
SEQUENCE_CASES(list, std::list<int>)
ADD_CASE(list_splice, c.splice(c.end(), other), std::list<int>, 1)
ADD_CASE(list_splice_one,
         c.splice(c.end(), other, other.begin()),
         std::list<int>,
         1)
ADD_CASE(list_splice_range,
         c.splice(c.end(), other, other.begin(), other.end()),
         std::list<int>,
         1)
ADD_CASE(list_merge, c.merge(other), std::list<int>, 1)

ASSOCIATIVE_CASES(map, Map, IntPair(1, 1), (1, 1))
ASSOCIATIVE_CASES(multimap, Multimap, IntPair(1, 1), (1, 1))
ASSOCIATIVE_CASES(unordered_map, UnorderedMap, IntPair(1, 1), (1, 1))
ASSOCIATIVE_CASES(unordered_multimap, UnorderedMultimap, IntPair(1, 1), (1, 1))
ASSOCIATIVE_CASES(set, std::set<int>, 1, (1))
ASSOCIATIVE_CASES(multiset, std::multiset<int>, 1, (1))
ASSOCIATIVE_CASES(unordered_set, std::unordered_set<int>, 1, (1))
ASSOCIATIVE_CASES(unordered_multiset, std::unordered_multiset<int>, 1, (1))
ADD_CASE(map_subscript, c[1] = 1, Map, IntPair(1, 1))
ADD_CASE(unordered_map_subscript, c[1] = 1, UnorderedMap, IntPair(1, 1))

// The move constructor leaves its source empty, which is trusted; the one that
// also takes an allocator moves the elements one by one when the allocators
// differ and leaves the source as it was, so the source's emptiness is not
// trusted there, not even once an erase has taken the model's size below 0
// (the _erase cases), and not even for equal allocators (FP_).

template <class T>
struct TaggedAllocator {
  using value_type = T;
  int tag;
  explicit TaggedAllocator(int t = 0) : tag(t) {}
  template <class U>
  TaggedAllocator(const TaggedAllocator<U>& other) : tag(other.tag) {}
  T* allocate(std::size_t n) { return std::allocator<T>().allocate(n); }
  void deallocate(T* p, std::size_t n) { std::allocator<T>().deallocate(p, n); }
};

template <class T, class U>
bool operator==(const TaggedAllocator<T>& lhs, const TaggedAllocator<U>& rhs) {
  return lhs.tag == rhs.tag;
}

template <class T, class U>
bool operator!=(const TaggedAllocator<T>& lhs, const TaggedAllocator<U>& rhs) {
  return !(lhs == rhs);
}

using TaggedList = std::list<int, TaggedAllocator<int>>;
using TaggedDeque = std::deque<int, TaggedAllocator<int>>;

int moved_from_list_ok() {
  std::list<int> source{1};
  std::list<int> destination(std::move(source));
  return read_if_not_empty(source, nullptr);
}

int unequal_allocator_moved_from_list_bad() {
  TaggedList source(1, 7, TaggedAllocator<int>(1));
  TaggedList destination(std::move(source), TaggedAllocator<int>(2));
  return read_if_not_empty(source, nullptr);
}

int unequal_allocator_moved_from_deque_bad() {
  TaggedDeque source(1, 9, TaggedAllocator<int>(1));
  TaggedDeque destination(std::move(source), TaggedAllocator<int>(2));
  return read_if_not_empty(source, nullptr);
}

template <typename C>
int erase_then_read(C& c, int* p) {
  c.erase(c.begin());
  return read_if_not_empty(c, p);
}

int unequal_allocator_moved_from_list_erase_bad() {
  TaggedList source(2, 7, TaggedAllocator<int>(1));
  TaggedList destination(std::move(source), TaggedAllocator<int>(2));
  return erase_then_read(source, nullptr);
}

int unequal_allocator_moved_from_deque_erase_bad() {
  TaggedDeque source(2, 9, TaggedAllocator<int>(1));
  TaggedDeque destination(std::move(source), TaggedAllocator<int>(2));
  return erase_then_read(source, nullptr);
}

int unequal_allocator_moved_to_deque_bad() {
  TaggedDeque source(1, 9, TaggedAllocator<int>(1));
  TaggedDeque destination(std::move(source), TaggedAllocator<int>(2));
  return read_if_not_empty(destination, nullptr);
}

int FP_equal_allocator_moved_from_deque_ok() {
  TaggedDeque source(1, 9, TaggedAllocator<int>(1));
  TaggedDeque destination(std::move(source), TaggedAllocator<int>(1));
  return read_if_not_empty(source, nullptr);
}

} // namespace container_size_validity
