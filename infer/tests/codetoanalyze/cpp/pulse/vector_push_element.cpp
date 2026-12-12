/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <vector>

// push_back and emplace_back of a trivially copyable record: the new element is a copy of the
// pushed record, so a lookup of a key that was just pushed finds it.
namespace vector_push_element {

struct Cached {
  int target;
  int stamp;
};

struct Key {
  int id;
  int generation;
};

struct Keyed {
  Key key;
  int stamp;
};

Cached* find_cached(std::vector<Cached>& v, int k) {
  auto it = std::find_if(
      v.begin(), v.end(), [k](const Cached& c) { return c.target == k; });
  return it == v.end() ? nullptr : &*it;
}

void braced_push_then_find_ok(int k) {
  std::vector<Cached> v;
  v.push_back({k, 0});
  find_cached(v, k)->stamp = 1;
}

void lvalue_push_then_find_ok(int k) {
  std::vector<Cached> v;
  Cached c{k, 0};
  v.push_back(c);
  find_cached(v, k)->stamp = 1;
}

void emplace_record_then_find_ok(int k) {
  std::vector<Cached> v;
  v.emplace_back(Cached{k, 0});
  find_cached(v, k)->stamp = 1;
}

void push_then_index_ok(int k) {
  std::vector<Cached> v;
  v.push_back({k, 7});
  if (v[0].target != k || v[0].stamp != 7) {
    int* p = nullptr;
    *p = 1;
  }
}

void nested_record_push_then_index_ok(int id) {
  std::vector<Keyed> v;
  Keyed kd{{id, 2}, 0};
  v.push_back(kd);
  if (v[0].key.id != id || v[0].key.generation != 2) {
    int* p = nullptr;
    *p = 1;
  }
}

// a lookup that cannot fail right after the registration, across member functions
struct Registry {
  std::vector<Cached> targets;
  void add(int k) { targets.push_back({k, 0}); }
  void refresh(int k) { ++find_cached(targets, k)->stamp; }
};

void add_then_refresh_ok(int k) {
  Registry r;
  r.add(k);
  r.refresh(k);
}

// a copy of the vector copies the elements: writing a field of one copy's
// element leaves the other's alone
void copy_keeps_elements_apart_ok() {
  std::vector<Cached> v;
  v.push_back({0, 0});
  std::vector<Cached> copy = v;
  if (v[0].target != 0) {
    return;
  }
  copy[0].target = 1;
  if (v[0].target != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// trivially copyable, with a constructor template that a non-const lvalue
// selects over the copy constructor
struct Bumped {
  int key;
  Bumped(int k) : key(k) {}
  template <class U>
  Bumped(U& other) : key(other.key + 1) {}
};

void push_back_const_lvalue_copies_ok() {
  std::vector<Bumped> v;
  const Bumped b(3);
  v.push_back(b);
  if (v[0].key != 3) {
    int* p = nullptr;
    *p = 1;
  }
}

// the registration first checks that the key is absent: the search of the
// still empty vector has to fail, or the key is never pushed
struct CheckedRegistry {
  std::vector<Cached> targets;
  void ensure(int k) {
    if (find_cached(targets, k) == nullptr) {
      targets.push_back({k, 0});
    }
  }
  void refresh(int k) { ++find_cached(targets, k)->stamp; }
};

void ensure_then_refresh_ok(int k) {
  CheckedRegistry r;
  r.ensure(k);
  r.refresh(k);
}

// controls: these lookups really fail, or the element really changed

void copy_written_element_bad() {
  std::vector<Cached> v;
  v.push_back({0, 0});
  std::vector<Cached> copy = v;
  copy[0].target = 1;
  if (copy[0].target == 1) {
    int* p = nullptr;
    *p = 1;
  }
}

// the constructor template runs: the element's key is 4
void emplace_non_const_lvalue_bad() {
  std::vector<Bumped> v;
  Bumped b(3);
  v.emplace_back(b);
  if (v[0].key == 4) {
    int* p = nullptr;
    *p = 1;
  }
}

void emplace_constructor_arguments_bad() {
  std::vector<Bumped> v;
  v.emplace_back(5);
  if (v[0].key == 5) {
    int* p = nullptr;
    *p = 1;
  }
}

void missing_key_bad() {
  std::vector<Cached> v;
  v.push_back({3, 0});
  find_cached(v, 4)->stamp = 1;
}

void empty_lookup_bad() {
  std::vector<Cached> v;
  find_cached(v, 3)->stamp = 1;
}

// the element is a copy: changing the source afterwards does not change it
void source_written_after_push_bad() {
  std::vector<Cached> v;
  Cached c{3, 0};
  v.push_back(c);
  c.target = 4;
  find_cached(v, 4)->stamp = 1;
}

void element_written_after_push_bad() {
  std::vector<Cached> v;
  v.push_back({3, 0});
  v[0].target = 5;
  find_cached(v, 3)->stamp = 1;
}

} // namespace vector_push_element
