/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <cstddef>
#include <iterator>
#include <new>
#include <utility>
#include <vector>

// An element of a std::vector is one cell however it is reached: through an
// iterator derived from begin(), by index, in this procedure or in a callee.

namespace vector_element_one_cell {

struct Target {
  int count = 0;
  void use() { ++count; }
};

using Targets = std::vector<Target*>;

Target global_target;

// --- offsets and copies in one procedure ---

void begin_offset_null_bad() {
  Target target;
  Targets targets;
  targets.push_back(&target);
  targets.push_back(nullptr);
  auto it = targets.begin() + 1;
  (*it)->use();
}

void next_of_begin_null_bad() {
  Target target;
  Targets targets;
  targets.push_back(&target);
  targets.push_back(nullptr);
  auto it = std::next(targets.begin());
  (*it)->use();
}

void copy_write_null_then_original_bad() {
  Target target;
  Targets targets;
  targets.push_back(&target);
  auto it = targets.begin();
  auto copy = it;
  *copy = nullptr;
  (*it)->use();
}

void begin_write_keeps_other_element_null_bad() {
  Target target;
  Target other;
  Targets targets = {&target, nullptr};
  *targets.begin() = &other;
  targets[1]->use();
}

void begin_plus_var_null_bad(Targets& targets, int i) {
  targets[i] = nullptr;
  (*(targets.begin() + i))->use();
}

void begin_plus_var_nonnull_ok(Targets& targets, int i) {
  targets[i] = &global_target;
  (*(targets.begin() + i))->use();
}

void begin_plus_var_then_step_null_bad(Targets& targets, int i) {
  targets[i + 1] = nullptr;
  auto it = targets.begin() + i;
  ++it;
  (*it)->use();
}

void begin_plus_var_then_step_nonnull_ok(Targets& targets, int i) {
  targets[i + 1] = &global_target;
  auto it = targets.begin() + i;
  ++it;
  (*it)->use();
}

// --- a callee that moves or reassigns the caller's iterator ---
//
// The element read through the iterator follows its current position, however
// the position was reached.

void step_through_reference(Targets::iterator& it) { ++it; }

void offset_through_reference(Targets::iterator& it) { it += 1; }

void assign_second_through_reference(Targets& targets, Targets::iterator& it) {
  it = targets.begin() + 1;
}

void assign_end_through_reference(Targets& targets, Targets::iterator& it) {
  it = targets.end();
}

void assign_through_reference(Targets::iterator& it, Targets::iterator other) {
  it = other;
}

void helper_step_ok() {
  Target target;
  Targets targets;
  targets.reserve(2);
  targets.push_back(nullptr);
  targets.push_back(&target);
  auto it = targets.begin();
  step_through_reference(it);
  (*it)->use();
}

void helper_step_write_then_first_bad() {
  Target target;
  Targets targets;
  targets.reserve(2);
  targets.push_back(nullptr);
  targets.push_back(&target);
  auto it = targets.begin();
  step_through_reference(it);
  *it = &target;
  targets[0]->use();
}

void helper_offset_ok() {
  Target target;
  Targets targets;
  targets.reserve(2);
  targets.push_back(nullptr);
  targets.push_back(&target);
  auto it = targets.begin();
  offset_through_reference(it);
  (*it)->use();
}

void helper_offset_write_then_first_bad() {
  Target target;
  Targets targets;
  targets.reserve(2);
  targets.push_back(nullptr);
  targets.push_back(&target);
  auto it = targets.begin();
  offset_through_reference(it);
  *it = &target;
  targets[0]->use();
}

void helper_assign_ok() {
  Target target;
  Targets targets;
  targets.reserve(2);
  targets.push_back(nullptr);
  targets.push_back(&target);
  auto it = targets.begin();
  assign_second_through_reference(targets, it);
  (*it)->use();
}

void helper_assign_write_then_first_bad() {
  Target target;
  Targets targets;
  targets.reserve(2);
  targets.push_back(nullptr);
  targets.push_back(&target);
  auto it = targets.begin();
  assign_second_through_reference(targets, it);
  *it = &target;
  targets[0]->use();
}

void helper_assign_caller_iterator_ok() {
  Target target;
  Targets targets;
  targets.reserve(2);
  targets.push_back(nullptr);
  targets.push_back(&target);
  auto it = targets.begin();
  assign_through_reference(it, targets.begin() + 1);
  (*it)->use();
}

void helper_assign_caller_iterator_write_then_first_bad() {
  Target target;
  Targets targets;
  targets.reserve(2);
  targets.push_back(nullptr);
  targets.push_back(&target);
  auto it = targets.begin();
  assign_through_reference(it, targets.begin() + 1);
  *it = &target;
  targets[0]->use();
}

void helper_end_then_back_ok() {
  Target target;
  Targets targets;
  targets.reserve(2);
  targets.push_back(nullptr);
  targets.push_back(&target);
  auto it = targets.begin() + 1;
  assign_end_through_reference(targets, it);
  --it;
  (*it)->use();
}

void local_step_ok() {
  Target target;
  Targets targets;
  targets.reserve(2);
  targets.push_back(nullptr);
  targets.push_back(&target);
  auto it = targets.begin();
  ++it;
  (*it)->use();
}

void local_step_write_then_first_bad() {
  Target target;
  Targets targets;
  targets.reserve(2);
  targets.push_back(nullptr);
  targets.push_back(&target);
  auto it = targets.begin();
  ++it;
  *it = &target;
  targets[0]->use();
}

// --- a callee that reads or writes through the caller's iterator ---

Target* read_through_reference(const Targets::iterator& it) { return *it; }

Target* read_through_value(Targets::iterator it) { return *it; }

void write_through_reference(Targets::iterator& it, Target* value) {
  *it = value;
}

void write_through_value(Targets::iterator it, Target* value) { *it = value; }

void helper_read_reference_bad() {
  Target target;
  Targets targets{&target};
  auto it = targets.begin();
  *it = nullptr;
  read_through_reference(it)->use();
}

void helper_read_reference_ok() {
  Target target;
  Targets targets{nullptr};
  auto it = targets.begin();
  *it = &target;
  read_through_reference(it)->use();
}

void helper_read_value_bad() {
  Target target;
  Targets targets{&target};
  auto it = targets.begin();
  *it = nullptr;
  read_through_value(it)->use();
}

void helper_read_value_ok() {
  Target target;
  Targets targets{nullptr};
  auto it = targets.begin();
  *it = &target;
  read_through_value(it)->use();
}

void helper_write_reference_bad() {
  Target target;
  Targets targets{&target};
  auto it = targets.begin();
  write_through_reference(it, nullptr);
  (*it)->use();
}

void helper_write_reference_ok() {
  Target target;
  Targets targets{&target};
  auto it = targets.begin();
  *it = nullptr;
  write_through_reference(it, &target);
  (*it)->use();
}

void helper_write_value_bad() {
  Target target;
  Targets targets{&target};
  auto it = targets.begin();
  write_through_value(it, nullptr);
  (*it)->use();
}

void helper_write_value_ok() {
  Target target;
  Targets targets{&target};
  auto it = targets.begin();
  *it = nullptr;
  write_through_value(it, &target);
  (*it)->use();
}

void helper_write_then_index_bad() {
  Target target;
  Targets targets{&target};
  auto it = targets.begin();
  write_through_reference(it, nullptr);
  targets[0]->use();
}

void copy_destroyed_keeps_iterator_ok() {
  Target target;
  Targets targets{&target};
  auto it = targets.begin();
  {
    Targets copy = targets;
    copy.push_back(nullptr);
  }
  (*it)->use();
}

void helper_stepped_copy_bad() {
  Target target;
  Targets targets{&target, &target};
  auto first = targets.begin();
  auto second = first;
  step_through_reference(second);
  ++first;
  *first = nullptr;
  (*second)->use();
}

void helper_stepped_copy_ok() {
  Target target;
  Targets targets{&target, &target};
  auto first = targets.begin();
  auto second = first;
  step_through_reference(second);
  *first = nullptr;
  (*second)->use();
}

void locally_stepped_copy_bad() {
  Target target;
  Targets targets{&target, &target};
  auto first = targets.begin();
  auto second = first;
  ++second;
  ++first;
  *first = nullptr;
  (*second)->use();
}

// --- a callee that reaches one element by iterator and by index ---
//
// In the callee the two accesses are two cells; in the caller they are one
// element, so the store through it is checked against the caller's element.

void iterator_read_then_index_store(Targets& targets, Targets::iterator it) {
  Target* first = *it;
  targets[0]->count = 1;
  (void)first;
}

void index_read_then_iterator_store(Targets& targets, Targets::iterator it) {
  Target* first = targets[0];
  (*it)->count = 1;
  (void)first;
}

void iterator_store(Targets::iterator it) { (*it)->count = 1; }

void second_by_iterator_and_index(Targets& targets, Targets::iterator it) {
  Target* second = *it;
  targets[1]->count = 1;
  (void)second;
}

void mixed_helper_null_bad() {
  Targets targets{nullptr};
  iterator_read_then_index_store(targets, targets.begin());
}

void mixed_helper_nonnull_ok() {
  Target target;
  Targets targets{&target};
  iterator_read_then_index_store(targets, targets.begin());
}

void mixed_helper_reverse_null_bad() {
  Targets targets{nullptr};
  index_read_then_iterator_store(targets, targets.begin());
}

void mixed_helper_reverse_nonnull_ok() {
  Target target;
  Targets targets{&target};
  index_read_then_iterator_store(targets, targets.begin());
}

void iterator_helper_null_bad() {
  Targets targets{nullptr};
  iterator_store(targets.begin());
}

void mixed_helper_after_step_null_bad() {
  Target target;
  Targets targets{&target, nullptr};
  auto current = targets.begin();
  auto copy = current;
  ++copy;
  second_by_iterator_and_index(targets, copy);
}

// --- a callee that writes one element by index and then by iterator ---
//
// The later write is the one the caller sees.

void write_index_then_iterator(Targets& targets,
                               Targets::iterator it,
                               Target* by_index,
                               Target* by_iterator) {
  targets[0] = by_index;
  *it = by_iterator;
}

void iterator_write_last_null_bad() {
  Target target;
  Targets targets{&target};
  write_index_then_iterator(targets, targets.begin(), &target, nullptr);
  targets[0]->use();
}

void iterator_write_last_nonnull_ok() {
  Target target;
  Targets targets{&target};
  write_index_then_iterator(targets, targets.begin(), nullptr, &target);
  targets[0]->use();
}

// the order of the two writes survives a call that forwards them

void write_iterator_then_index(Targets& targets,
                               Targets::iterator it,
                               Target* by_iterator,
                               Target* by_index) {
  *it = by_iterator;
  targets[0] = by_index;
}

void forward_iterator_then_index(Targets& targets,
                                 Targets::iterator it,
                                 Target* by_iterator,
                                 Target* by_index) {
  write_iterator_then_index(targets, it, by_iterator, by_index);
}

void forward_index_then_iterator(Targets& targets,
                                 Targets::iterator it,
                                 Target* by_index,
                                 Target* by_iterator) {
  write_index_then_iterator(targets, it, by_index, by_iterator);
}

void forwarded_index_write_last_null_bad() {
  Target target;
  Targets targets{&target};
  forward_iterator_then_index(targets, targets.begin(), &target, nullptr);
  targets[0]->use();
}

void forwarded_index_write_last_nonnull_ok() {
  Target target;
  Targets targets{&target};
  forward_iterator_then_index(targets, targets.begin(), nullptr, &target);
  targets[0]->use();
}

void forwarded_iterator_write_last_null_bad() {
  Target target;
  Targets targets{&target};
  forward_index_then_iterator(targets, targets.begin(), &target, nullptr);
  targets[0]->use();
}

void forwarded_iterator_write_last_nonnull_ok() {
  Target target;
  Targets targets{&target};
  forward_index_then_iterator(targets, targets.begin(), nullptr, &target);
  targets[0]->use();
}

// writes to two fields of one element, one by index and one by iterator, are
// both seen

struct Pair {
  Target* left;
  Target* right;
};

void write_left_by_index_right_by_iterator(std::vector<Pair>& pairs,
                                           std::vector<Pair>::iterator it) {
  pairs[0].left = nullptr;
  it->right = nullptr;
}

void field_written_by_index_null_bad() {
  Target target;
  std::vector<Pair> pairs{{&target, &target}};
  write_left_by_index_right_by_iterator(pairs, pairs.begin());
  pairs[0].left->use();
}

void field_written_by_iterator_null_bad() {
  Target target;
  std::vector<Pair> pairs{{&target, &target}};
  write_left_by_index_right_by_iterator(pairs, pairs.begin());
  pairs[0].right->use();
}

// --- a callee that writes one element by one name and reads it by the other ---
//
// The summary does not say whether the read came before the write, so the
// value read is unknown to the caller.

void index_write_then_iterator_use(Targets& targets,
                                   Targets::iterator it,
                                   Target* target) {
  targets[0] = target;
  (*it)->use();
}

void iterator_write_then_index_use(Targets& targets,
                                   Targets::iterator it,
                                   Target* target) {
  *it = target;
  targets[0]->use();
}

void index_write_then_iterator_use_ok() {
  Target target;
  Targets targets{nullptr};
  index_write_then_iterator_use(targets, targets.begin(), &target);
}

void iterator_write_then_index_use_ok() {
  Target target;
  Targets targets{nullptr};
  iterator_write_then_index_use(targets, targets.begin(), &target);
}

// the read is of the null just written, which the caller cannot tell
void FN_index_write_null_then_iterator_use_bad() {
  Target target;
  Targets targets{&target};
  index_write_then_iterator_use(targets, targets.begin(), nullptr);
}

void index_write_then_iterator_test(Targets& targets,
                                    Targets::iterator it,
                                    Target* target) {
  targets[0] = target;
  if (*it != nullptr) {
    targets[0]->use();
  }
}

// the callee's path on which the value read is not null is kept although the
// value read is the null just written
void FP_index_write_null_then_iterator_test_ok() {
  Target target;
  Targets targets{&target};
  index_write_then_iterator_test(targets, targets.begin(), nullptr);
}

// --- many elements: reading through iterators keeps the indexed elements ---

#define PUSH4(v, p) \
  v.push_back(p);   \
  v.push_back(p);   \
  v.push_back(p);   \
  v.push_back(p)

#define PUSH32(v, p) \
  PUSH4(v, p);       \
  PUSH4(v, p);       \
  PUSH4(v, p);       \
  PUSH4(v, p);       \
  PUSH4(v, p);       \
  PUSH4(v, p);       \
  PUSH4(v, p);       \
  PUSH4(v, p)

#define READ4(it)  \
  ++it;            \
  (void)*it;       \
  ++it;            \
  (void)*it;       \
  ++it;            \
  (void)*it;       \
  ++it;            \
  (void)*it

void thirty_three_elements_null_bad() {
  Target target;
  Targets targets;
  targets.reserve(64);
  targets.push_back(nullptr);
  PUSH32(targets, &target);
  auto it = targets.begin();
  ++it;
  (*it)->use();
  targets[0]->use();
}

void thirty_nine_elements_null_bad() {
  Target target;
  Targets targets;
  targets.reserve(64);
  targets.push_back(nullptr);
  PUSH32(targets, &target);
  PUSH4(targets, &target);
  targets.push_back(&target);
  targets.push_back(&target);
  auto it = targets.begin();
  ++it;
  (*it)->use();
  ++it;
  (*it)->use();
  targets[0]->use();
}

void thirty_three_elements_all_read_null_bad() {
  Target target;
  Targets targets;
  targets.reserve(64);
  targets.push_back(nullptr);
  PUSH32(targets, &target);
  auto it = targets.begin();
  READ4(it);
  READ4(it);
  READ4(it);
  READ4(it);
  READ4(it);
  READ4(it);
  READ4(it);
  READ4(it);
  targets[0]->use();
}

// a store through an iterator into an element known by index is kept while
// the vector grows within its capacity
void iterator_store_then_growth_null_bad() {
  Target target;
  Targets targets;
  targets.reserve(100);
  PUSH32(targets, &target);
  targets.push_back(&target);
  auto it = targets.begin() + 1;
  *it = nullptr;
  PUSH32(targets, &target);
  (*it)->use();
}

// --- vectors copied, moved and erased ---

void iterator_survives_other_vector_begin_null_bad() {
  Target target;
  Targets targets{&target};
  Targets others{&target};
  auto it = targets.begin();
  *it = nullptr;
  (void)others.begin();
  (*it)->use();
}

void copied_vector_begin_null_bad() {
  Target target;
  Targets targets{&target};
  Targets copy = targets;
  copy[0] = nullptr;
  (*copy.begin())->use();
}

void copied_vector_keeps_source_ok() {
  Target target;
  Targets targets{&target};
  auto it = targets.begin();
  Targets copy = targets;
  copy[0] = nullptr;
  (*it)->use();
}

void moved_vector_begin_null_bad() {
  Target target;
  Targets targets{&target};
  auto it = targets.begin();
  Targets moved = std::move(targets);
  moved[0] = nullptr;
  (*it)->use();
}

void erase_keeps_prefix_null_bad() {
  Target target;
  Targets targets{nullptr, &target, &target};
  auto it = targets.begin();
  targets.erase(targets.begin() + 2);
  (*it)->use();
}

void erase_keeps_prefix_nonnull_ok() {
  Target target;
  Targets targets{&target, nullptr, &target};
  auto it = targets.begin();
  targets.erase(targets.begin() + 1);
  (*it)->use();
}

// the elements after an erase at begin() are not those the old base named
void erase_at_begin_drops_base_ok() {
  Target target;
  Targets targets{nullptr, &target};
  targets.erase(targets.begin());
  (*targets.begin())->use();
}

void index_then_stale_iterator_after_push_back_bad() {
  Target target;
  Targets targets;
  targets.reserve(2);
  targets.push_back(&target);
  targets.push_back(&target);
  auto it = targets.begin() + 1;
  targets[1]->use();
  targets.push_back(&target);
  (*it)->use();
}

// --- an element destroyed in place through a begin() iterator ---
//
// The iterator only needs the element's storage, so destroying the element in
// place and building a new one there leaves the iterator usable. A use of the
// destroyed element itself is still reported.

struct Resource {
  Target* target;
  ~Resource() {}
};

void reconstruct_in_place_loop_ok() {
  Target target;
  std::vector<Resource> resources;
  resources.push_back(Resource{&target});
  for (auto it = resources.begin(); it != resources.end(); ++it) {
    it->~Resource();
    new (&*it) Resource{&target};
  }
}

void reconstruct_then_step_ok() {
  Target target;
  std::vector<Resource> resources;
  resources.push_back(Resource{&target});
  resources.push_back(Resource{&target});
  auto it = resources.begin();
  it->~Resource();
  new (&*it) Resource{&target};
  ++it;
  it->target->use();
}

void destroyed_then_field_read_bad() {
  Target target;
  std::vector<Resource> resources;
  resources.push_back(Resource{&target});
  auto it = resources.begin();
  it->~Resource();
  it->target->use();
  new (&*it) Resource{&target};
}

// --- iterators whose position is not computed from begin() ---
//
// An iterator from end() or from std::find has a position the analysis cannot
// relate to the elements, so it still reads a cell of its own, unless the
// program compared it with a position computed from begin().

void position_compared_with_begin_null_bad() {
  Target target;
  Targets targets{&target, nullptr};
  auto it = std::find(targets.begin(), targets.end(), nullptr);
  if (it == targets.begin() + 1) {
    (*it)->use();
  }
}

// a write through the iterator before the comparison is not lost when the
// iterator turns out to name an element known by index

void write_before_position_proof_null_bad() {
  Target first;
  Target second;
  Targets targets{&first, &second};
  auto it = std::find(targets.begin(), targets.end(), &second);
  if (it != targets.end()) {
    *it = nullptr;
    if (it == targets.begin() + 1) {
      (*it)->use();
    }
  }
}

void write_before_position_proof_nonnull_ok() {
  Target target;
  Targets targets{&target, nullptr};
  auto it = std::find(targets.begin(), targets.end(), nullptr);
  if (it != targets.end()) {
    *it = &target;
    if (it == targets.begin() + 1) {
      (*it)->use();
    }
  }
}

void FN_end_decrement_null_back_bad() {
  Target target;
  Targets targets;
  targets.push_back(&target);
  targets.push_back(nullptr);
  auto it = targets.end();
  --it;
  (*it)->use();
}

void FN_find_result_null_bad() {
  Targets targets;
  targets.push_back(nullptr);
  auto it = std::find(targets.begin(), targets.end(), nullptr);
  if (it != targets.end()) {
    (*it)->use();
  }
}

// --- a vector with its own allocator ---
//
// Only vectors with the standard allocator share their elements between
// iterators and indexing; indexing alone still finds the null element.

template <typename T>
struct OwnAllocator {
  using value_type = T;
  OwnAllocator() = default;
  template <typename U>
  OwnAllocator(const OwnAllocator<U>&) {}
  T* allocate(std::size_t n) {
    return static_cast<T*>(::operator new(n * sizeof(T)));
  }
  void deallocate(T* p, std::size_t) { ::operator delete(p); }
};

template <typename T, typename U>
bool operator==(const OwnAllocator<T>&, const OwnAllocator<U>&) {
  return true;
}

template <typename T, typename U>
bool operator!=(const OwnAllocator<T>&, const OwnAllocator<U>&) {
  return false;
}

using OwnTargets = std::vector<Target*, OwnAllocator<Target*>>;

void own_allocator_index_null_bad() {
  Target target;
  OwnTargets targets;
  targets.push_back(&target);
  targets.push_back(nullptr);
  targets[1]->use();
}

void FN_own_allocator_begin_offset_null_bad() {
  Target target;
  OwnTargets targets;
  targets.push_back(&target);
  targets.push_back(nullptr);
  (*(targets.begin() + 1))->use();
}

} // namespace vector_element_one_cell
