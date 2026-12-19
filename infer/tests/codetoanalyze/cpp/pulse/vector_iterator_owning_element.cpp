/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <deque>
#include <memory>
#include <vector>

namespace vector_iterator_owning_element {

// An owning element: destroying it frees what it holds.
struct Owner {
  char* p;
  ~Owner() { free(p); }
};

// A non-owning element, for the true positives.
struct Box {
  char* p;
};

static void fill(std::vector<Owner>& v) {
  v.push_back(Owner{nullptr});
  v.push_back(Owner{nullptr});
}

// KNOWN LIMITATION. When a local vector dies, its destructor model destroys
// only the elements it reaches through a constant index, but an iterator (and
// so a range-for reference) reaches its element through a different cell,
// keyed by the iterator's position. The element written through the iterator
// is never destroyed, and what it owns reads as leaked. Every spelling below
// hits it, with or without a step, forward or reverse.
void FP_begin_arrow_ok() {
  std::vector<Owner> v;
  fill(v);
  auto it = v.begin();
  it->p = (char*)malloc(16);
}

void FP_prefix_inc_then_arrow_ok() {
  std::vector<Owner> v;
  fill(v);
  auto it = v.begin();
  ++it;
  it->p = (char*)malloc(16);
}

void FP_prefix_inc_combined_ok() {
  std::vector<Owner> v;
  fill(v);
  auto it = v.begin();
  (++it)->p = (char*)malloc(16);
}

void FP_end_dec_then_arrow_ok() {
  std::vector<Owner> v;
  fill(v);
  auto it = v.end();
  --it;
  it->p = (char*)malloc(16);
}

void FP_end_dec_combined_ok() {
  std::vector<Owner> v;
  fill(v);
  auto it = v.end();
  (*--it).p = (char*)malloc(16);
}

void FP_rbegin_arrow_ok() {
  std::vector<Owner> v;
  fill(v);
  auto it = v.rbegin();
  it->p = (char*)malloc(16);
}

void FP_rbegin_inc_then_arrow_ok() {
  std::vector<Owner> v;
  fill(v);
  auto it = v.rbegin();
  ++it;
  it->p = (char*)malloc(16);
}

void FP_rbegin_inc_then_star_ok() {
  std::vector<Owner> v;
  fill(v);
  auto it = v.rbegin();
  ++it;
  (*it).p = (char*)malloc(16);
}

void FP_rend_dec_then_arrow_ok() {
  std::vector<Owner> v;
  fill(v);
  auto it = v.rend();
  --it;
  it->p = (char*)malloc(16);
}

void FP_reverse_loop_ok() {
  std::vector<Owner> v;
  fill(v);
  for (auto it = v.rbegin(); it != v.rend(); ++it) {
    it->p = (char*)malloc(16);
  }
}

void FP_range_for_ok() {
  std::vector<Owner> v;
  fill(v);
  for (auto& o : v) {
    o.p = (char*)malloc(16);
  }
}

void FP_unique_ptr_inc_reset_ok() {
  std::vector<std::unique_ptr<Box>> v;
  v.push_back(nullptr);
  v.push_back(nullptr);
  auto it = v.begin();
  ++it;
  it->reset(new Box{nullptr});
}

void FP_unique_ptr_rbegin_inc_reset_ok() {
  std::vector<std::unique_ptr<Box>> v;
  v.push_back(nullptr);
  v.push_back(nullptr);
  auto it = v.rbegin();
  ++it;
  it->reset(new Box{nullptr});
}

// The same element written through a constant index is destroyed.
void index_write_ok() {
  std::vector<Owner> v;
  fill(v);
  v[1].p = (char*)malloc(16);
}

void back_write_ok() {
  std::vector<Owner> v;
  fill(v);
  v.back().p = (char*)malloc(16);
}

// Control: the same write through a deque iterator produces no warning.
void deque_inc_arrow_ok() {
  std::deque<Owner> d;
  d.push_back(Owner{nullptr});
  d.push_back(Owner{nullptr});
  auto it = d.begin();
  ++it;
  it->p = (char*)malloc(16);
}

// TRUE POSITIVES: the elements own nothing, so destroying the vector makes the
// pointers unreachable while the allocations stay live.
void box_inc_arrow_bad() {
  std::vector<Box> v;
  v.push_back(Box{nullptr});
  v.push_back(Box{nullptr});
  auto it = v.begin();
  ++it;
  it->p = (char*)malloc(16);
}

void box_rbegin_inc_arrow_bad() {
  std::vector<Box> v;
  v.push_back(Box{nullptr});
  v.push_back(Box{nullptr});
  auto it = v.rbegin();
  ++it;
  it->p = (char*)malloc(16);
}

// TRUE POSITIVE: the first allocation is overwritten before the owner frees.
void index_overwrite_bad() {
  std::vector<Owner> v;
  fill(v);
  v[1].p = (char*)malloc(16);
  v[1].p = (char*)malloc(16);
}

} // namespace vector_iterator_owning_element
