/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <new>
#include <vector>

namespace vector_iterator_index_read {

struct Target {
  int count = 0;
  void use() { ++count; }
};

// No default member initialiser: this file is also compiled as C++11, where an
// initialiser would stop Holder being an aggregate and Holder{...} would not
// compile.
struct Holder {
  Target* target;
};

// --- scalar elements, read back through every accessor ---
//
// Indexing, at(), front() and an iterator whose element index is known read
// the element push_back stored.

void scalar_index_null_bad() {
  std::vector<Target*> targets;
  targets.push_back(nullptr);
  targets[0]->use();
}

void scalar_at_null_bad() {
  std::vector<Target*> targets;
  targets.push_back(nullptr);
  targets.at(0)->use();
}

void scalar_front_null_bad() {
  std::vector<Target*> targets;
  targets.push_back(nullptr);
  targets.front()->use();
}

void scalar_begin_null_bad() {
  std::vector<Target*> targets;
  targets.push_back(nullptr);
  auto it = targets.begin();
  (*it)->use();
}

void scalar_range_for_null_bad() {
  std::vector<Target*> targets;
  targets.push_back(nullptr);
  for (Target* target : targets) {
    target->use();
  }
}

void scalar_iterator_loop_null_bad() {
  std::vector<Target*> targets;
  targets.push_back(nullptr);
  for (auto it = targets.begin(); it != targets.end(); ++it) {
    (*it)->use();
  }
}

// A non-null element stays non-null through the same accessors.

void scalar_index_nonnull_ok() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(&target);
  targets[0]->use();
}

void scalar_begin_nonnull_ok() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(&target);
  auto it = targets.begin();
  (*it)->use();
}

void scalar_range_for_nonnull_ok() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(&target);
  for (Target* entry : targets) {
    entry->use();
  }
}

// --- struct elements: the field of an element read back through an iterator ---
//
// FN: pushing a trivially copyable object does not run its copy constructor,
// so the element has no contents whichever accessor reads it.

void FN_struct_index_null_bad() {
  std::vector<Holder> holders;
  holders.push_back(Holder{nullptr});
  holders[0].target->use();
}

void FN_struct_begin_null_bad() {
  std::vector<Holder> holders;
  holders.push_back(Holder{nullptr});
  auto it = holders.begin();
  it->target->use();
}

void FN_struct_range_for_null_bad() {
  std::vector<Holder> holders;
  holders.push_back(Holder{nullptr});
  for (const Holder& holder : holders) {
    holder.target->use();
  }
}

// a field written through operator[] is read back through an iterator
void struct_index_write_null_then_iterate_bad() {
  Target target;
  std::vector<Holder> holders;
  holders.push_back(Holder{&target});
  holders[0].target = nullptr;
  holders.begin()->target->use();
}

void struct_range_for_nonnull_ok() {
  Target target;
  std::vector<Holder> holders;
  holders.push_back(Holder{&target});
  for (const Holder& holder : holders) {
    holder.target->use();
  }
}

// --- traversal: the index has to follow ++ and -- ---

void traversal_second_element_null_bad() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(&target);
  targets.push_back(nullptr);
  auto it = targets.begin();
  ++it;
  (*it)->use();
}

void traversal_first_element_nonnull_ok() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(&target);
  targets.push_back(nullptr);
  auto it = targets.begin();
  (*it)->use();
}

void traversal_step_back_nonnull_ok() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(&target);
  targets.push_back(nullptr);
  auto it = targets.begin();
  ++it;
  --it;
  (*it)->use();
}

// --- invalidation controls: these must keep reporting ---

void invalidated_by_push_back_bad() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(&target);
  auto it = targets.begin();
  targets.push_back(&target);
  (*it)->use();
}

void invalidated_by_clear_bad() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(&target);
  auto it = targets.begin();
  targets.clear();
  (*it)->use();
}

// FN: a raw pointer to a scalar element dereferenced without a subscript reads
// a cell of the array, not of element 0 (data()[0] would read the element).
void FN_scalar_data_null_bad() {
  std::vector<Target*> targets;
  targets.push_back(nullptr);
  (*targets.data())->use();
}

// --- writes through an iterator read by index, and the reverse ---
//
// An iterator and indexing reach the same element, so a value written through
// one is seen through the other.

void iterator_write_nonnull_then_index_ok() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(nullptr);
  *targets.begin() = &target;
  targets[0]->use();
}

void iterator_write_nonnull_then_at_ok() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(nullptr);
  auto it = targets.begin();
  *it = &target;
  targets.at(0)->use();
}

void iterator_write_nonnull_then_front_ok() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(nullptr);
  *targets.begin() = &target;
  targets.front()->use();
}

void iterator_write_null_then_index_bad() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(&target);
  *targets.begin() = nullptr;
  targets[0]->use();
}

void index_write_null_then_iterate_bad() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(&target);
  targets[0] = nullptr;
  (*targets.begin())->use();
}

// an end() iterator moved back designates the last element
void end_minus_one_write_null_then_back_bad() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(&target);
  *(targets.end() - 1) = nullptr;
  targets.back()->use();
}

// --- data(): data()[i] is element i, but data()-> without a subscript reads a
// cell of the array itself, not element 0 (FN_/FP_) ---

void FN_data_field_write_null_then_index_bad() {
  Target target;
  std::vector<Holder> holders;
  holders.push_back(Holder{&target});
  holders[0].target = &target;
  holders.data()->target = nullptr;
  holders[0].target->use();
}

void FP_data_field_write_nonnull_then_index_ok() {
  Target target;
  std::vector<Holder> holders;
  holders.push_back(Holder{nullptr});
  holders[0].target = nullptr;
  holders.data()->target = &target;
  holders[0].target->use();
}

// --- a copy has its own elements ---

void copy_write_does_not_change_source_ok() {
  Target target;
  std::vector<Holder> source;
  source.push_back(Holder{&target});
  source[0].target = &target;
  std::vector<Holder> copy(source);
  copy[0].target = nullptr;
  source[0].target->use();
}

void copy_write_null_then_copy_read_bad() {
  Target target;
  std::vector<Holder> source;
  source.push_back(Holder{&target});
  source[0].target = &target;
  std::vector<Holder> copy(source);
  copy[0].target = nullptr;
  copy[0].target->use();
}

// a field written through data()-> belongs to each vector's own array
void data_field_of_copy_does_not_change_source_ok() {
  Target target;
  std::vector<Holder> source(1);
  source.data()->target = &target;
  std::vector<Holder> copy(source);
  copy.data()->target = nullptr;
  source.data()->target->use();
}

void data_field_of_copy_write_null_then_read_bad() {
  Target target;
  std::vector<Holder> source(1);
  source.data()->target = &target;
  std::vector<Holder> copy(source);
  copy.data()->target = nullptr;
  copy.data()->target->use();
}

// destroying a copy leaves the source's elements alone
void source_after_copy_destroyed_ok() {
  Target target;
  std::vector<Holder> source(1);
  {
    std::vector<Holder> copy(source);
    copy[0].target = nullptr;
  }
  source[0].target = &target;
  source[0].target->use();
}

void source_after_copy_destroyed_bad() {
  std::vector<Holder> source(1);
  {
    std::vector<Holder> copy(source);
    copy[0].target = nullptr;
  }
  source[0].target = nullptr;
  source[0].target->use();
}

// a copy constructor that is not memberwise decides the copied value itself
struct NullingCopy {
  Target* target = nullptr;
  NullingCopy() = default;
  NullingCopy(const NullingCopy&) : target(nullptr) {}
};

void nulling_copy_then_copy_read_bad() {
  Target target;
  std::vector<NullingCopy> source(1);
  source[0].target = &target;
  std::vector<NullingCopy> copy(source);
  source[0].target = nullptr;
  copy[0].target->use();
}

Target repaired;

struct RepairingCopy {
  Target* target = nullptr;
  RepairingCopy() = default;
  RepairingCopy(const RepairingCopy&) : target(&repaired) {}
};

void repairing_copy_then_copy_read_ok() {
  std::vector<RepairingCopy> source(1);
  source[0].target = nullptr;
  std::vector<RepairingCopy> copy(source);
  source[0].target = &repaired;
  copy[0].target->use();
}

// --- two iterators designating the same element compare equal ---

void same_element_iterators_bad() {
  Target target;
  std::vector<Target*> targets{&target, &target};
  auto it = targets.begin();
  ++it;
  if (it == targets.end() - 1) {
    Target* none = nullptr;
    none->use();
  }
}

void same_element_iterators_not_equal_ok() {
  Target target;
  std::vector<Target*> targets{&target, &target};
  auto it = targets.begin();
  ++it;
  if (it != targets.end() - 1) {
    Target* none = nullptr;
    none->use();
  }
}

// an iterator found equal to end() is past-the-end, but its slot is not: an
// element appended in place makes a new begin() designate it
void compare_empty_then_append_in_place_ok() {
  Target target;
  std::vector<Target*> targets;
  targets.reserve(2);
  if (targets.begin() != targets.end()) {
    return;
  }
  targets.push_back(&target);
  (*targets.begin())->use();
}

void compare_empty_then_append_in_place_bad() {
  std::vector<Target*> targets;
  targets.reserve(2);
  if (targets.begin() != targets.end()) {
    return;
  }
  targets.push_back(nullptr);
  (*targets.begin())->use();
}

void compare_tail_then_append_in_place_ok() {
  Target target;
  std::vector<Target*> targets;
  targets.reserve(3);
  targets.push_back(&target);
  if (++targets.begin() != targets.end()) {
    return;
  }
  targets.push_back(&target);
  (*++targets.begin())->use();
}

void compare_tail_then_append_in_place_bad() {
  Target target;
  std::vector<Target*> targets;
  targets.reserve(3);
  targets.push_back(&target);
  if (++targets.begin() != targets.end()) {
    return;
  }
  targets.push_back(nullptr);
  (*++targets.begin())->use();
}

void compare_then_unconditional_bad() {
  Target target;
  std::vector<Target*> targets;
  targets.reserve(2);
  targets.push_back(&target);
  targets.push_back(&target);
  volatile bool equal = (++targets.begin() == targets.end() - 1);
  (void)equal;
  Target* none = nullptr;
  none->use();
}

// --- data() takes an address: element 0 destroyed in place is not accessed ---

struct Owner {
  Target* owned = nullptr;
  ~Owner() { delete owned; }
};

Owner* data_after_destruction_in_place_ok(std::vector<Owner>& owners) {
  if (owners.empty()) {
    return nullptr;
  }
  owners[0].~Owner();
  Owner* storage = owners.data();
  new (storage) Owner();
  return storage;
}

} // namespace vector_iterator_index_read
