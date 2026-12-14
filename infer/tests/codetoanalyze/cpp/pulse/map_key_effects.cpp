/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <map>
#include <memory>
#include <unordered_map>
#include <utility>

namespace map_key_effects {

using Raw = std::unordered_map<int, int*>;
using Smart = std::unordered_map<int, std::shared_ptr<int>>;
using Ord = std::map<int, int*>;

// writes made by a callee reach the caller's saved iterators

static void assign_subscript(Raw& m) { m[1] = nullptr; }
static void assign_symbolic(Raw& m, int k) { m[k] = nullptr; }
static void assign_at(Raw& m) { m.at(1) = nullptr; }
static void read_key(const Raw& m) { (void)m.find(1); }
static void reset_smart(Smart& m) { m[1].reset(); }

int callee_subscript_saved_bad() {
  Raw m;
  int x = 7;
  m[1] = &x;
  auto it = m.find(1);
  if (it == m.end()) {
    return 0;
  }
  assign_subscript(m);
  int* p = nullptr;
  return it->second == nullptr ? *p : 0;
}

int callee_symbolic_find_bad() {
  Raw m;
  int x = 7;
  m[1] = &x;
  assign_symbolic(m, 1);
  auto it = m.find(1);
  int* p = nullptr;
  return it != m.end() && it->second == nullptr ? *p : 0;
}

int callee_symbolic_saved_bad(int k) {
  Raw m;
  int x = 7;
  m[1] = &x;
  auto it = m.find(1);
  if (it == m.end()) {
    return 0;
  }
  assign_symbolic(m, k);
  int* p = nullptr;
  return it->second == nullptr ? *p : 0;
}

int callee_at_saved_bad() {
  Raw m;
  int x = 7;
  m[1] = &x;
  auto it = m.find(1);
  if (it == m.end()) {
    return 0;
  }
  assign_at(m);
  int* p = nullptr;
  return it->second == nullptr ? *p : 0;
}

int callee_find_then_assign_bad() {
  Raw m;
  int x = 7;
  m[1] = &x;
  auto it = m.find(1);
  if (it == m.end()) {
    return 0;
  }
  read_key(m);
  m[1] = nullptr;
  int* p = nullptr;
  return it->second == nullptr ? *p : 0;
}

int smart_reset_callee_bad() {
  Smart m;
  m[1] = std::make_shared<int>(3);
  auto it = m.find(1);
  if (it == m.end()) {
    return 0;
  }
  reset_smart(m);
  int* p = nullptr;
  return it->second.get() == nullptr ? *p : 0;
}

int at_symbolic_bad(int k) {
  Raw m;
  int x = 7;
  m[1] = &x;
  if (k != 1) {
    return 0;
  }
  m.at(k) = nullptr;
  auto it = m.find(1);
  return it == m.end() ? 0 : *it->second;
}

int smart_value_kept_ok() {
  struct Value {
    int value = 37;
  };
  std::unordered_map<int, std::shared_ptr<Value>> m;
  m[1] = std::make_shared<Value>();
  auto it = m.find(1);
  return it == m.end() ? 0 : it->second->value;
}

// erasing an element through an iterator

int stale_after_erase_iterator_bad(int k) {
  Ord m;
  int x = 7;
  m[1] = &x;
  m[2] = &x;
  auto it = m.find(k);
  if (it == m.end()) {
    return 0;
  }
  m.erase(it);
  auto& q = m[1];
  int* p = nullptr;
  return q == nullptr ? *p : 0;
}

int stale_other_key_erase_ok() {
  Ord m;
  int x = 7;
  m[1] = &x;
  m[2] = &x;
  auto it = m.find(2);
  if (it == m.end()) {
    return 0;
  }
  m.erase(it);
  auto& q = m[1];
  return *q;
}

int ordered_other_iterator_erase_count_bad() {
  std::map<int, int> m;
  m[1] = 1;
  m[2] = 2;
  auto it = m.find(2);
  if (it == m.end()) {
    return 0;
  }
  m.erase(it);
  int* p = nullptr;
  return m.count(1) ? *p : 0;
}

int ordered_other_iterator_erase_find_bad() {
  std::map<int, int> m;
  m[1] = 1;
  m[2] = 2;
  auto it = m.find(2);
  if (it == m.end()) {
    return 0;
  }
  m.erase(it);
  int* p = nullptr;
  return m.find(1) != m.end() ? *p : 0;
}

int ordered_other_key_erase_control_bad() {
  std::map<int, int> m;
  m[1] = 1;
  m[2] = 2;
  m.erase(2);
  int* p = nullptr;
  return m.count(1) ? *p : 0;
}

int unordered_other_iterator_erase_count_bad() {
  std::unordered_map<int, int> m;
  m[1] = 1;
  m[2] = 2;
  auto it = m.find(2);
  if (it == m.end()) {
    return 0;
  }
  m.erase(it);
  int* p = nullptr;
  return m.count(1) ? *p : 0;
}

int ordered_other_iterator_erase_keeps_value_ok() {
  std::map<int, int> m;
  m[1] = 1;
  m[2] = 2;
  auto it = m.find(2);
  if (it == m.end()) {
    return 0;
  }
  m.erase(it);
  int* p = nullptr;
  return m[1] == 0 ? *p : 0;
}

static void erase_one(std::map<int, int>& m) { m.erase(1); }

int erase_missing_keeps_end_ok(std::map<int, int>& m) {
  auto it = m.find(1);
  if (it != m.end()) {
    return 0;
  }
  erase_one(m);
  return it == m.end() ? 1 : 2;
}

// keys and values converted to the types of the map

int narrow_key_emplace_bad() {
  std::unordered_map<unsigned char, int> m;
  m.emplace(257, 9);
  int* p = nullptr;
  return m.count(static_cast<unsigned char>(1)) ? *p : 0;
}

int unordered_swap_bad() {
  std::unordered_map<int, int> a, b;
  a[1] = 1;
  b[2] = 2;
  a.swap(b);
  int* p = nullptr;
  return a.count(2) ? *p : 0;
}

#if __cplusplus >= 201703L
static void assign_ia(Raw& m) { m.insert_or_assign(1, static_cast<int*>(nullptr)); }
static void assign_smart(Smart& m) { m.insert_or_assign(1, nullptr); }

int callee_insert_or_assign_saved_bad() {
  Raw m;
  int x = 7;
  m[1] = &x;
  auto it = m.find(1);
  if (it == m.end()) {
    return 0;
  }
  assign_ia(m);
  int* p = nullptr;
  return it->second == nullptr ? *p : 0;
}

int smart_assign_callee_bad() {
  Smart m;
  m[1] = std::make_shared<int>(3);
  auto it = m.find(1);
  if (it == m.end()) {
    return 0;
  }
  assign_smart(m);
  int* p = nullptr;
  return it->second.get() == nullptr ? *p : 0;
}

int smart_assign_object_bad() {
  Smart m;
  m[1] = std::make_shared<int>(3);
  auto it = m.find(1);
  if (it == m.end()) {
    return 0;
  }
  std::shared_ptr<int> empty;
  m.insert_or_assign(1, empty);
  int* p = nullptr;
  return it->second.get() == nullptr ? *p : 0;
}

int narrow_key_try_emplace_control_bad() {
  std::unordered_map<unsigned char, int> m;
  m.try_emplace(static_cast<unsigned char>(1), 9);
  int* p = nullptr;
  return m.count(static_cast<unsigned char>(1)) ? *p : 0;
}

int narrow_value_assign_bad() {
  std::unordered_map<int, unsigned char> m;
  m[1] = 1;
  m.insert_or_assign(1, 256);
  auto it = m.find(1);
  int* p = nullptr;
  return it != m.end() && it->second == 0 ? *p : 0;
}

int ordered_extract_bad() {
  std::map<int, int> m;
  m[1] = 1;
  auto node = m.extract(1);
  int* p = nullptr;
  return m.count(1) == 0 ? *p : 0;
}

int unordered_merge_bad() {
  std::unordered_map<int, int> dest, src;
  dest[1] = 1;
  src[2] = 2;
  dest.merge(src);
  int* p = nullptr;
  return dest.count(2) ? *p : 0;
}
#endif

// a reference for a symbolic key, with many keys known: the default path budget suffices

static void register_keys(std::unordered_map<int, int>& m) {
  m[1] = 1;
  m[2] = 2;
  m[3] = 3;
  m[4] = 4;
  m[5] = 5;
  m[6] = 6;
  m[7] = 7;
  m[8] = 8;
  m[9] = 9;
  m[10] = 10;
  m[11] = 11;
  m[12] = 12;
  m[13] = 13;
  m[14] = 14;
  m[15] = 15;
  m[16] = 16;
  m[17] = 17;
  m[18] = 18;
  m[19] = 19;
  m[20] = 20;
  m[21] = 21;
  m[22] = 22;
  m[23] = 23;
  m[24] = 24;
  m[25] = 25;
}

int fallback_after_subscript_bad(int k) {
  std::unordered_map<int, int> m;
  register_keys(m);
  int v = m[k];
  if (k == 42) {
    return *static_cast<int*>(nullptr);
  }
  return v;
}

int last_key_after_subscript_bad(int k) {
  std::unordered_map<int, int> m;
  register_keys(m);
  int v = m[k];
  if (k == 25) {
    return *static_cast<int*>(nullptr);
  }
  return v;
}

int first_key_after_subscript_bad(int k) {
  std::unordered_map<int, int> m;
  register_keys(m);
  int v = m[k];
  if (k == 1) {
    return *static_cast<int*>(nullptr);
  }
  return v;
}

int no_alias_fanout_control_bad(int k) {
  std::unordered_map<int, int> m;
  register_keys(m);
  if (k == 42) {
    return *static_cast<int*>(nullptr);
  }
  return m[k];
}

} // namespace map_key_effects
