/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <deque>
#include <list>
#include <map>
#include <set>
#include <unordered_map>
#include <unordered_set>
#include <utility>

namespace container_size_validity_17 {

// The C++14 and C++17 ways a container of a modelled kind comes to hold an
// element, each applied in a callee to an empty container from its caller; the
// others, the empty controls and the explanation are in
// cpp/pulse/container_size_validity.cpp.

template <typename C>
int read_if_not_empty(C& c, int* p) {
  auto it = c.begin();
  if (it != c.end()) {
    return *p;
  }
  return 0;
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

#define ANY_CASES(NAME, C, V) \
  ADD_CASE(NAME##_exchange, std::exchange(c, other), C, V)

#define ASSOCIATIVE_CASES(NAME, C, V)                                        \
  ANY_CASES(NAME, C, V)                                                      \
  ADD_CASE(NAME##_merge, c.merge(other), C, V)                               \
  ADD_CASE(NAME##_node_insert, c.insert(other.extract(other.begin())), C, V) \
  ADD_CASE(NAME##_node_insert_hint,                                          \
           c.insert(c.end(), other.extract(other.begin())),                  \
           C,                                                                \
           V)

#define MAP_CASES(NAME, C)                                                     \
  ASSOCIATIVE_CASES(NAME, C, IntPair(1, 1))                                    \
  ADD_CASE(NAME##_try_emplace, c.try_emplace(1, 1), C, IntPair(1, 1))          \
  ADD_CASE(                                                                    \
      NAME##_try_emplace_hint, c.try_emplace(c.end(), 1, 1), C, IntPair(1, 1)) \
  ADD_CASE(NAME##_insert_or_assign, c.insert_or_assign(1, 1), C, IntPair(1, 1)) \
  ADD_CASE(NAME##_insert_or_assign_hint,                                       \
           c.insert_or_assign(c.end(), 1, 1),                                  \
           C,                                                                  \
           IntPair(1, 1))

using IntPair = std::pair<const int, int>;
using Map = std::map<int, int>;
using Multimap = std::multimap<int, int>;
using UnorderedMap = std::unordered_map<int, int>;
using UnorderedMultimap = std::unordered_multimap<int, int>;

ANY_CASES(deque, std::deque<int>, 1)
ANY_CASES(list, std::list<int>, 1)
MAP_CASES(map, Map)
MAP_CASES(unordered_map, UnorderedMap)
ASSOCIATIVE_CASES(multimap, Multimap, IntPair(1, 1))
ASSOCIATIVE_CASES(unordered_multimap, UnorderedMultimap, IntPair(1, 1))
ASSOCIATIVE_CASES(set, std::set<int>, 1)
ASSOCIATIVE_CASES(multiset, std::multiset<int>, 1)
ASSOCIATIVE_CASES(unordered_set, std::unordered_set<int>, 1)
ASSOCIATIVE_CASES(unordered_multiset, std::unordered_multiset<int>, 1)

} // namespace container_size_validity_17
