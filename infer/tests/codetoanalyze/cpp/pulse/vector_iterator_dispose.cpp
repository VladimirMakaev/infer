/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <memory>
#include <vector>

namespace vector_iterator_dispose {

// an owning element: destroying it frees what it holds
struct Owner {
  char* p;
  ~Owner() { free(p); }
};

// a non-owning element
struct Box {
  char* p;
};

struct IntBox {
  int* p;
};

static void fill(std::vector<Owner>& v) {
  v.push_back(Owner{nullptr});
  v.push_back(Owner{nullptr});
}

// --- an element written through an iterator is the one destroyed with the vector ---

void local_begin_ok() {
  std::vector<Owner> v;
  v.push_back(Owner{nullptr});
  auto it = v.begin();
  it->p = (char*)malloc(16);
}

void local_begin_plus_one_ok() {
  std::vector<Owner> v;
  v.push_back(Owner{nullptr});
  v.push_back(Owner{nullptr});
  auto it = v.begin() + 1;
  it->p = (char*)malloc(16);
}

void local_end_decrement_ok() {
  std::vector<Owner> v;
  v.push_back(Owner{nullptr});
  v.push_back(Owner{nullptr});
  auto it = v.end();
  --it;
  it->p = (char*)malloc(16);
}

void unique_ptr_increment_ok() {
  std::vector<std::unique_ptr<Box>> v;
  v.push_back(nullptr);
  v.push_back(nullptr);
  auto it = v.begin();
  ++it;
  it->reset(new Box{nullptr});
}

// FP: a vector filled by a callee has no known size here, so the element written through its
// iterator is not the one clear() destroys (see FP_helper_filled_begin_ok).
void FP_clear_after_iterator_write_ok() {
  std::vector<Owner> v;
  fill(v);
  auto it = v.begin();
  it->p = (char*)malloc(16);
  v.clear();
}

void pop_back_after_iterator_write_ok() {
  std::vector<Owner> v;
  v.push_back(Owner{nullptr});
  auto it = v.begin();
  it->p = (char*)malloc(16);
  v.pop_back();
}

// FP: as above, for the element the vector's destructor destroys after pop_back()
void FP_pop_back_keeps_other_element_ok() {
  std::vector<Owner> v;
  fill(v);
  auto it = v.begin();
  it->p = (char*)malloc(16);
  v.pop_back();
}

char pop_back_then_use_bad() {
  std::vector<Owner> v;
  v.push_back(Owner{nullptr});
  auto it = v.begin();
  char* q = (char*)malloc(16);
  if (q == nullptr) {
    return 0;
  }
  it->p = q;
  v.pop_back();
  return *q;
}

// --- an element is overwritten through either view ---

void iterator_then_null_leak_bad() {
  std::vector<Owner> v;
  v.push_back(Owner{nullptr});
  v.begin()->p = (char*)malloc(16);
  v[0].p = nullptr;
}

void iterator_then_null_clear_leak_bad() {
  std::vector<Owner> v;
  v.push_back(Owner{nullptr});
  v.begin()->p = (char*)malloc(16);
  v[0].p = nullptr;
  v.clear();
}

void iterator_overwrite_bad() {
  std::vector<Owner> v;
  fill(v);
  auto it = v.begin();
  it->p = (char*)malloc(16);
  it->p = (char*)malloc(16);
}

void iterator_then_index_overwrite_bad() {
  std::vector<Owner> v;
  fill(v);
  auto it = v.begin();
  it->p = (char*)malloc(16);
  v[0].p = (char*)malloc(16);
}

void index_then_iterator_overwrite_bad() {
  std::vector<Owner> v;
  fill(v);
  v[0].p = (char*)malloc(16);
  auto it = v.begin();
  it->p = (char*)malloc(16);
}

void index_write_read_through_iterator_bad() {
  std::vector<IntBox> v;
  v.push_back(IntBox{nullptr});
  int x = 0;
  v.begin()->p = &x;
  v[0].p = nullptr;
  *v.begin()->p = 1;
}

// --- pop_back() ends the lifetime of the last element, and a new one takes its place ---

void pop_then_regrow_ok() {
  std::vector<Owner> v;
  v.reserve(2);
  v.push_back(Owner{nullptr});
  v.push_back(Owner{nullptr});
  (v.begin() + 1)->p = (char*)malloc(16);
  v.pop_back();
  v.push_back(Owner{nullptr});
}

void pop_regrow_pop_ok() {
  std::vector<Owner> v;
  v.reserve(2);
  v.push_back(Owner{nullptr});
  v.push_back(Owner{nullptr});
  (v.begin() + 1)->p = (char*)malloc(16);
  v.pop_back();
  v.push_back(Owner{nullptr});
  v.pop_back();
}

void same_pointer_through_both_views_ok() {
  std::vector<Owner> v;
  v.reserve(2);
  v.push_back(Owner{nullptr});
  v.push_back(Owner{nullptr});
  char* p = (char*)malloc(16);
  v[1].p = p;
  (v.begin() + 1)->p = p;
  v.pop_back();
}

void null_pop_then_regrow_and_write_ok() {
  std::vector<Owner> v;
  v.reserve(2);
  v.push_back(Owner{nullptr});
  v.push_back(Owner{nullptr});
  (v.begin() + 1)->p = nullptr;
  v.pop_back();
  v.push_back(Owner{nullptr});
  (v.begin() + 1)->p = nullptr;
}

void null_after_regrown_vector_bad() {
  {
    std::vector<Owner> v;
    v.reserve(2);
    v.push_back(Owner{nullptr});
    v.push_back(Owner{nullptr});
    (v.begin() + 1)->p = nullptr;
    v.pop_back();
    v.push_back(Owner{nullptr});
  }
  int* p = nullptr;
  *p = 1;
}

// --- end() taken before and after a push_back() ---

void old_end_reads_first_element_bad() {
  std::vector<IntBox> v;
  v.reserve(2);
  v.push_back(IntBox{nullptr});
  auto old_last = v.end() - 1;
  v.push_back(IntBox{nullptr});
  auto new_last = v.end() - 1;
  int x = 0;
  v[0].p = nullptr;
  v[1].p = &x;
  *old_last->p = 1;
}

void new_end_reads_second_element_ok() {
  std::vector<IntBox> v;
  v.reserve(2);
  v.push_back(IntBox{nullptr});
  auto old_last = v.end() - 1;
  v.push_back(IntBox{nullptr});
  auto new_last = v.end() - 1;
  int x = 0;
  v[0].p = nullptr;
  v[1].p = &x;
  *new_last->p = 1;
}

// --- iterators into removed elements are invalidated, and slots a resize left behind are not
// read as the new elements ---

void deref_iterator_after_pop_bad() {
  int x = 0;
  std::vector<int*> v;
  v.reserve(2);
  v.push_back(&x);
  v.push_back(&x);
  auto iter = v.begin() + 1;
  *iter = nullptr;
  v.pop_back();
  **iter = 1;
}

void deref_iterator_after_pop_regrow_bad() {
  int x = 0;
  std::vector<int*> v;
  v.reserve(2);
  v.push_back(&x);
  v.push_back(&x);
  auto iter = v.begin() + 1;
  *iter = nullptr;
  v.pop_back();
  v.push_back(&x);
  **iter = 1;
}

int deref_last_after_pop_bad() {
  std::vector<int> v;
  v.push_back(1);
  v.push_back(2);
  auto last = v.end() - 1;
  v.pop_back();
  return *last;
}

void shrink_then_fill_ok() {
  int x = 0;
  std::vector<int*> v;
  v.reserve(2);
  v.push_back(&x);
  v.push_back(nullptr);
  v.resize(1);
  v.resize(2, &x);
  **(v.begin() + 1) = 1;
}

void shrink_then_fill_leak_bad() {
  int x = 0;
  std::vector<int*> v;
  v.reserve(2);
  v.push_back(&x);
  v.push_back(nullptr);
  v.resize(1);
  v.resize(2, &x);
  if (*(v.begin() + 1) != nullptr) {
    malloc(16);
  }
}

static int read_second(std::vector<int*>& v) { return **(v.begin() + 1); }

int shrink_then_fill_through_callee_ok() {
  int x = 7;
  std::vector<int*> v;
  v.reserve(2);
  v.push_back(&x);
  v.push_back(nullptr);
  v.resize(1);
  v.resize(2, &x);
  return read_second(v);
}

int deref_iterator_after_shrink_bad() {
  std::vector<int> v;
  v.reserve(2);
  v.push_back(1);
  v.push_back(2);
  auto second = v.begin() + 1;
  v.resize(1);
  return *second;
}

// an iterator computed after the shrink and the growth reaches the new element, although its
// position is the one of the invalidated iterator
void shrink_regrow_then_new_iterator_ok() {
  int x = 0;
  std::vector<int*> v;
  v.reserve(2);
  v.push_back(&x);
  v.push_back(&x);
  auto old_second = v.begin() + 1;
  v.resize(1);
  v.resize(2, &x);
  **(v.begin() + 1) = 1;
}

void iterator_write_then_shrink_read_bad() {
  int x = 0;
  std::vector<IntBox> v;
  v.reserve(2);
  v.push_back(IntBox{&x});
  v.push_back(IntBox{&x});
  v.begin()->p = nullptr;
  v.resize(1);
  *v.begin()->p = 1;
}

// --- leaks still reported ---

void non_owning_element_bad() {
  std::vector<Box> v;
  v.push_back(Box{nullptr});
  v.push_back(Box{nullptr});
  auto it = v.begin();
  ++it;
  it->p = (char*)malloc(16);
}

void plain_leak_bad() { malloc(16); }

// FP: a vector filled by a callee has no known size here, so the positions of its iterators have
// no index and the element written through one is not the one the vector's destructor destroys.
void FP_helper_filled_begin_ok() {
  std::vector<Owner> v;
  fill(v);
  auto it = v.begin();
  it->p = (char*)malloc(16);
}

// FP: as above
void FP_helper_filled_increment_ok() {
  std::vector<Owner> v;
  fill(v);
  auto it = v.begin();
  ++it;
  it->p = (char*)malloc(16);
}

// FN: a callee does not know the size of the vector it receives, so its iterator does not reach
// the element its caller wrote.
static int deref_first(std::vector<IntBox>& v) { return *v.begin()->p; }

int FN_callee_reads_first_element_bad() {
  std::vector<IntBox> v;
  v.push_back(IntBox{nullptr});
  v[0].p = nullptr;
  return deref_first(v);
}

// FP: the position of end() of a vector whose size is not known has no index, so the element
// written through it is not the one the vector's destructor destroys.
void FP_helper_filled_end_decrement_ok() {
  std::vector<Owner> v;
  fill(v);
  auto it = v.end();
  --it;
  it->p = (char*)malloc(16);
}

// FP: as above, through the library's reverse iterator, which starts from end()
void FP_helper_filled_rbegin_ok() {
  std::vector<Owner> v;
  fill(v);
  auto it = v.rbegin();
  it->p = (char*)malloc(16);
}

// FP: the element written through the library's reverse iterator is not reached at its index
// here, even for a vector whose size is known, so it is not the element the vector destroys.
void FP_unique_ptr_rbegin_ok() {
  std::vector<std::unique_ptr<Box>> v;
  v.push_back(nullptr);
  v.push_back(nullptr);
  auto it = v.rbegin();
  it->reset(new Box{nullptr});
}

// FP: the end of a range-for over a vector filled by a callee is not tied to its size, so
// iterations past the two elements are explored too, and what they write is not destroyed with
// the vector.
void FP_helper_filled_range_for_ok() {
  std::vector<Owner> v;
  fill(v);
  for (auto& o : v) {
    o.p = (char*)malloc(16);
  }
}

} // namespace vector_iterator_dispose
