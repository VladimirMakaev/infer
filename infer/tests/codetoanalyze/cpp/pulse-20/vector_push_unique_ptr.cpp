/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <memory>
#include <utility>
#include <vector>

// A unique_ptr moved into a vector: the element owns the object and the source is left empty.
namespace vector_push_unique_ptr {

struct Entry {
  int target;
  int value;
};

Entry* find_entry(std::vector<std::unique_ptr<Entry>>& v, int k) {
  auto it = std::find_if(v.begin(), v.end(), [k](const std::unique_ptr<Entry>& e) {
    return e->target == k;
  });
  return it == v.end() ? nullptr : it->get();
}

void push_then_find_ok(int k) {
  std::vector<std::unique_ptr<Entry>> v;
  v.push_back(std::make_unique<Entry>(Entry{k, 0}));
  find_entry(v, k)->value = 1;
}

void moved_lvalue_push_then_find_ok(int k) {
  std::vector<std::unique_ptr<Entry>> v;
  auto owned = std::make_unique<Entry>(Entry{k, 0});
  v.push_back(std::move(owned));
  find_entry(v, k)->value = 1;
}

void emplace_moved_then_index_ok(int k) {
  std::vector<std::unique_ptr<Entry>> v;
  auto owned = std::make_unique<Entry>(Entry{k, 0});
  v.emplace_back(std::move(owned));
  if (v[0]->target != k) {
    int* p = nullptr;
    *p = 1;
  }
}

void push_then_index_ok() {
  std::vector<std::unique_ptr<Entry>> v;
  v.push_back(std::make_unique<Entry>(Entry{3, 0}));
  if (v[0]->target != 3) {
    int* p = nullptr;
    *p = 1;
  }
}

// pushed in a callee, looked up again in the caller
void add_entry(std::vector<std::unique_ptr<Entry>>& v, int k) {
  v.push_back(std::make_unique<Entry>(Entry{k, 0}));
}

void callee_push_then_find_ok(int k) {
  std::vector<std::unique_ptr<Entry>> v;
  add_entry(v, k);
  find_entry(v, k)->value = 1;
}

// controls

void missing_key_bad() {
  std::vector<std::unique_ptr<Entry>> v;
  v.push_back(std::make_unique<Entry>(Entry{3, 0}));
  find_entry(v, 4)->value = 1;
}

void empty_lookup_bad() {
  std::vector<std::unique_ptr<Entry>> v;
  find_entry(v, 3)->value = 1;
}

// a moved-from unique_ptr is empty
int moved_from_deref_bad() {
  std::vector<std::unique_ptr<Entry>> v;
  auto owned = std::make_unique<Entry>(Entry{3, 0});
  v.push_back(std::move(owned));
  return owned->target;
}

// still empty after the vector grew for a second element
int moved_from_after_growth_bad() {
  std::vector<std::unique_ptr<Entry>> v;
  auto first = std::make_unique<Entry>(Entry{1, 0});
  auto second = std::make_unique<Entry>(Entry{2, 0});
  v.push_back(std::move(first));
  v.push_back(std::move(second));
  return first->target;
}

// The second element is found after the vector grew. KNOWN LIMITATION, as for the in-place
// unique_ptr elements of vector_reallocation_positions.cpp: growing forgets the elements already
// in the vector, so the first one's pointee reads as leaked.
void FP_second_after_growth_ok() {
  std::vector<std::unique_ptr<Entry>> v;
  v.push_back(std::make_unique<Entry>(Entry{1, 0}));
  v.push_back(std::make_unique<Entry>(Entry{2, 0}));
  if (v[1]->target != 2) {
    int* p = nullptr;
    *p = 1;
  }
}

// the element really changed after the push
void element_reset_after_push_bad() {
  std::vector<std::unique_ptr<Entry>> v;
  v.push_back(std::make_unique<Entry>(Entry{3, 0}));
  v[0].reset();
  v[0]->value = 1;
}

} // namespace vector_push_unique_ptr
