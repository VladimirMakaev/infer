/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <iterator>
#include <memory>
#include <utility>
#include <vector>

namespace vector_iterator_loop_exit {

struct Box {
  char* p;
};

struct IntBox {
  int* p;
};

// an owning element: destroying it frees what it holds
struct Owner {
  char* p;
  ~Owner() { free(p); }
};

// --- a loop over a vector built in the same procedure reaches its exit ---

void range_for_leak_bad() {
  std::vector<Box> v;
  v.push_back(Box{nullptr});
  for (auto& b : v) {
    b.p = (char*)malloc(16);
  }
}

void iterator_loop_leak_bad() {
  std::vector<Box> v;
  v.push_back(Box{nullptr});
  for (auto it = v.begin(); it != v.end(); ++it) {
    it->p = (char*)malloc(16);
  }
}

void iterator_loop_two_elements_leak_bad() {
  std::vector<Box> v;
  v.push_back(Box{nullptr});
  v.push_back(Box{nullptr});
  for (auto it = v.begin(); it != v.end(); ++it) {
    it->p = (char*)malloc(16);
  }
}

void end_decrement_loop_leak_bad() {
  std::vector<Box> v;
  v.push_back(Box{nullptr});
  auto it = v.end();
  while (it != v.begin()) {
    --it;
    it->p = (char*)malloc(16);
  }
}

void null_after_range_for_bad() {
  std::vector<int> v;
  v.push_back(1);
  v.push_back(2);
  int sum = 0;
  for (int x : v) {
    sum += x;
  }
  int* p = nullptr;
  *p = sum;
}

void null_after_init_list_range_for_bad() {
  std::vector<int> v{1, 2};
  int sum = 0;
  for (int x : v) {
    sum += x;
  }
  int* p = nullptr;
  *p = sum;
}

void null_after_reserve_range_for_bad() {
  std::vector<int> v;
  v.reserve(4);
  v.push_back(1);
  int sum = 0;
  for (int x : v) {
    sum += x;
  }
  int* p = nullptr;
  *p = sum;
}

void step_reaches_end_bad() {
  std::vector<int> v;
  v.push_back(1);
  auto it = v.begin();
  ++it;
  if (it == v.end()) {
    int* p = nullptr;
    *p = 1;
  }
}

void begin_plus_one_is_end_bad() {
  std::vector<int> v;
  v.push_back(1);
  if (v.begin() + 1 == v.end()) {
    int* p = nullptr;
    *p = 1;
  }
}

void erase_loop_then_null_bad() {
  std::vector<int> v;
  v.push_back(1);
  v.push_back(2);
  for (auto it = v.begin(); it != v.end();) {
    if (*it == 1) {
      it = v.erase(it);
    } else {
      ++it;
    }
  }
  int* p = nullptr;
  *p = 1;
}

// --- after the exit of an erase loop, the vector is iterated again ---

void erase_loop_middle_then_range_for_ok() {
  int x = 0;
  std::vector<int*> v;
  v.push_back(&x);
  v.push_back(nullptr);
  v.push_back(&x);
  for (auto it = v.begin(); it != v.end();) {
    if (*it == nullptr) {
      it = v.erase(it);
    } else {
      ++it;
    }
  }
  for (int* q : v) {
    *q = 1;
  }
}

void erase_loop_then_count_ok() {
  int x = 0;
  std::vector<int*> v;
  v.push_back(&x);
  v.push_back(nullptr);
  for (auto it = v.begin(); it != v.end();) {
    if (*it == nullptr) {
      it = v.erase(it);
    } else {
      ++it;
    }
  }
  int n = 0;
  for (int* q : v) {
    (void)q;
    n++;
  }
}

void erase_then_range_for_ok() {
  int x = 0;
  std::vector<int*> v;
  v.push_back(&x);
  v.push_back(nullptr);
  v.erase(v.begin() + 1);
  for (int* q : v) {
    *q = 1;
  }
}

int iterator_kept_across_erase_bad() {
  std::vector<int> v;
  v.push_back(1);
  v.push_back(2);
  auto it = v.begin() + 1;
  v.erase(v.begin());
  return *it;
}

// a callee whose only path goes through such a loop returns to its callers
static void loop_over_local_vector() {
  std::vector<int> v;
  v.push_back(1);
  for (int x : v) {
    (void)x;
  }
}

void null_after_call_bad() {
  loop_over_local_vector();
  int* p = nullptr;
  *p = 1;
}

// --- equal iterators reach the same element, and one equal to end() is end() ---

void equal_iterators_same_element_ok() {
  std::vector<IntBox> v;
  v.push_back(IntBox{nullptr});
  auto from_begin = v.begin();
  auto from_end = v.end() - 1;
  if (from_begin == from_end) {
    int x = 0;
    from_begin->p = nullptr;
    from_end->p = &x;
    *from_begin->p = 1;
  }
}

void equal_iterators_free_ok() {
  std::vector<IntBox> v;
  v.push_back(IntBox{nullptr});
  auto from_begin = v.begin();
  auto from_end = v.end() - 1;
  if (from_begin == from_end) {
    from_begin->p = (int*)malloc(16);
    free(from_end->p);
  }
}

int deref_iterator_equal_to_end_bad() {
  std::vector<int> v;
  v.push_back(1);
  auto it = v.begin() + 1;
  if (it == v.end()) {
    return *it;
  }
  return 0;
}

// --- the iterator equal to end() becomes end(), not the positions computed like it ---

void append_after_observing_retired_position_ok() {
  std::vector<IntBox> v;
  v.reserve(2);
  int x = 0;
  v.push_back(IntBox{&x});
  const auto then_end = v.begin() + 1;
  if (then_end != v.end()) {
    return;
  }
  v.push_back(IntBox{&x});
  *std::next(v.begin())->p = 1;
}

int reserved_append_refresh_end_then_read_ok() {
  std::vector<int> v;
  v.reserve(2);
  v.push_back(1);
  bool at_end = v.begin() + 1 == v.end();
  v.push_back(2);
  auto fresh_end = v.end();
  return *(v.begin() + 1);
}

void reserved_append_masks_later_bug_bad() {
  std::vector<int> v;
  v.reserve(2);
  v.push_back(1);
  bool at_end = v.begin() + 1 == v.end();
  v.push_back(2);
  int observed = *(v.begin() + 1);
  int* p = nullptr;
  *p = observed;
}

int step_back_from_end_then_append_ok() {
  std::vector<int> v;
  v.reserve(2);
  v.push_back(1);
  auto it = v.begin();
  while (it != v.end()) {
    ++it;
  }
  --it;
  v.push_back(2);
  return *(v.begin() + 1);
}

// --- positions taken before the size changed keep their index ---

void head_from_old_end_bad() {
  std::vector<int> v;
  v.reserve(2);
  v.push_back(0);
  auto old_head = v.end() - 1;
  v.push_back(1);
  auto tail_from_end = v.end() - 1;
  if (old_head != v.begin() + 1) {
    malloc(32);
  }
}

void head_from_old_end_decrement_bad() {
  std::vector<int> v;
  v.reserve(2);
  v.push_back(0);
  auto old_head = v.end();
  --old_head;
  v.push_back(1);
  auto tail_from_end = v.end();
  --tail_from_end;
  auto tail_from_begin = v.begin();
  ++tail_from_begin;
  if (old_head != tail_from_begin) {
    malloc(32);
  }
}

void head_from_old_end_before_pop_bad() {
  std::vector<int> v;
  v.push_back(0);
  v.push_back(1);
  auto old_head = v.end() - 2;
  v.pop_back();
  if (old_head == v.end() - 1) {
    malloc(32);
  }
}

// an iterator kept across erase() points into the array before the erase, whose elements are
// separate from those of the array after it: it is not compared by its index with the positions
// of that array
void erase_survivor_eq_then_write_ok() {
  std::vector<IntBox> v;
  v.reserve(3);
  v.resize(3);
  auto old = v.end() - 2;
  v.erase(v.begin() + 2);
  auto fresh = v.begin() + 1;
  if (old == fresh) {
    int x = 0;
    old->p = nullptr;
    fresh->p = &x;
    *old->p = 1;
  }
}

void erase_survivor_eq_then_free_ok() {
  std::vector<IntBox> v;
  v.reserve(3);
  v.resize(3);
  auto old = v.end() - 2;
  v.erase(v.begin() + 2);
  auto fresh = v.begin() + 1;
  if (old == fresh) {
    old->p = (int*)malloc(16);
    free(fresh->p);
  }
}

// a survivor stepped from begin() and the same step from the begin() after the erase compute the
// same position, as before this comparison of indices
void erase_survivor_equals_new_position_bad() {
  std::vector<int> v;
  v.push_back(1);
  v.push_back(2);
  v.push_back(3);
  auto it = v.begin();
  ++it;
  v.erase(v.begin() + 2);
  if (it == v.begin() + 1) {
    malloc(32);
  }
}

void erase_survivor_not_new_first_ok() {
  std::vector<int> v;
  v.push_back(1);
  v.push_back(2);
  v.push_back(3);
  auto it = v.begin();
  ++it;
  v.erase(v.begin() + 2);
  if (it == v.begin()) {
    int* p = nullptr;
    *p = 1;
  }
}

void moved_vector_loop_then_null_bad() {
  std::vector<int> v;
  v.push_back(1);
  auto it = v.begin();
  std::vector<int> w = std::move(v);
  for (; it != w.end(); ++it) {
  }
  int* p = nullptr;
  *p = 1;
}

// iterators into two different vectors are not compared by their indices
void unrelated_vectors_equal_ok() {
  std::vector<int> v;
  v.push_back(1);
  std::vector<int> w;
  w.push_back(1);
  if (v.begin() == w.begin()) {
    int* p = nullptr;
    *p = 1;
  }
}

// --- the loop runs exactly once per element (counting iterations, not reading elements) ---

void one_element_one_iteration_bad() {
  std::vector<int> v;
  v.push_back(1);
  int count = 0;
  for (int x : v) {
    (void)x;
    count++;
  }
  if (count == 1) {
    int* p = nullptr;
    *p = 1;
  }
}

void one_element_not_two_iterations_ok() {
  std::vector<int> v;
  v.push_back(1);
  int count = 0;
  for (int x : v) {
    (void)x;
    count++;
  }
  if (count == 2) {
    int* p = nullptr;
    *p = 1;
  }
}

// --- owning elements written in the loop are destroyed with the vector ---

void owner_range_for_ok() {
  std::vector<Owner> v;
  v.push_back(Owner{nullptr});
  for (auto& o : v) {
    o.p = (char*)malloc(16);
  }
}

void owner_iterator_loop_ok() {
  std::vector<Owner> v;
  v.push_back(Owner{nullptr});
  for (auto it = v.begin(); it != v.end(); ++it) {
    it->p = (char*)malloc(16);
  }
}

void unique_ptr_range_for_ok() {
  std::vector<std::unique_ptr<Box>> v;
  v.push_back(nullptr);
  for (auto& u : v) {
    u.reset(new Box{nullptr});
  }
}

// --- controls ---

// the reverse iterators come from the library's rbegin()/rend(), whose positions are not tracked:
// this loop already reached its exit
void reverse_loop_leak_bad() {
  std::vector<Box> v;
  v.push_back(Box{nullptr});
  auto it = v.rend();
  while (it != v.rbegin()) {
    --it;
    it->p = (char*)malloc(16);
  }
}

void vector_parameter_range_for_bad(std::vector<Box>& v) {
  for (auto& b : v) {
    b.p = nullptr;
  }
  int* p = nullptr;
  *p = 1;
}

// FN: as for any loop with a constant bound, the iterations after the unroll bound are not
// explored, so the exit of a loop over five elements is not reached.
void FN_null_after_range_for_five_elements_bad() {
  std::vector<int> v;
  v.push_back(1);
  v.push_back(2);
  v.push_back(3);
  v.push_back(4);
  v.push_back(5);
  for (int x : v) {
    (void)x;
  }
  int* p = nullptr;
  *p = 1;
}

} // namespace vector_iterator_loop_exit
