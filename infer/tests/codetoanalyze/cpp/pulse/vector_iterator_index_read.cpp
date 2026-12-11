/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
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
// Indexing, at(), front() and the iterators all reach the element push_back
// stored.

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
// These need the memberwise element transfer as well, which is a separate
// change: pushing a class object by value leaves the element unwritten, so
// there is no stored field for any accessor to find. The indexed case is in
// the list to show the gap is in the write, not in which cell is read.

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

// Silent today because the element is unwritten rather than because the value
// is known non-null; it becomes meaningful once the transfer lands.
void struct_range_for_nonnull_ok() {
  Target target;
  std::vector<Holder> holders;
  holders.push_back(Holder{&target});
  for (const Holder& holder : holders) {
    holder.target->use();
  }
}

// The field of an element the caller owns, written through an iterator and
// read by index, and the other way round.

void struct_arrow_write_null_then_index_bad(std::vector<Holder>& holders) {
  if (!holders.empty()) {
    holders.begin()->target = nullptr;
    holders[0].target->use();
  }
}

void struct_star_write_then_front_ok(std::vector<Holder>& holders, Target& target) {
  if (!holders.empty()) {
    (*holders.begin()).target = nullptr;
    holders.front().target = &target;
    holders.begin()->target->use();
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

void invalidated_second_position_bad() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(&target);
  targets.push_back(&target);
  auto it = targets.begin();
  ++it;
  targets.push_back(&target);
  (*it)->use();
}

// Stepping past an element destroyed in place is fine (see
// container_iterator_advance.cpp), using it is not.
void destroyed_in_place_then_used_bad(std::vector<Target>& targets) {
  if (!targets.empty()) {
    auto it = targets.begin();
    it->~Target();
    it->use();
  }
}

// A raw pointer into the array is dereferenced directly rather than through an
// array access, so it does not reach the element cell indexing, at() and front()
// share.
void FN_scalar_data_null_bad() {
  std::vector<Target*> targets;
  targets.push_back(nullptr);
  (*targets.data())->use();
}

// --- writes through an iterator read by index, and the reverse ---
//
// Every accessor reads and writes the same cell, so a value written through
// one is seen through the others.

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

void incremented_write_nonnull_then_index_ok() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(&target);
  targets.push_back(nullptr);
  auto it = targets.begin();
  ++it;
  *it = &target;
  targets[1]->use();
}

void incremented_write_null_then_index_bad() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(&target);
  targets.push_back(&target);
  auto it = targets.begin();
  ++it;
  *it = nullptr;
  targets[1]->use();
}

void end_minus_one_write_nonnull_then_back_ok() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(nullptr);
  *(targets.end() - 1) = &target;
  targets.back()->use();
}

void push_null(std::vector<Target*>& targets) { targets.push_back(nullptr); }

void callee_push_then_iterator_write_nonnull_ok() {
  Target target;
  std::vector<Target*> targets;
  push_null(targets);
  *targets.begin() = &target;
  targets[0]->use();
}

void callee_push_then_iterate_null_bad() {
  std::vector<Target*> targets;
  push_null(targets);
  for (Target* entry : targets) {
    entry->use();
  }
}

void data_index_write_nonnull_then_index_ok() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(nullptr);
  targets.data()[0] = &target;
  targets[0]->use();
}

// See FN_scalar_data_null_bad: a store through the pointer data() returns does
// not reach the element indexing reads.
void FP_data_deref_write_nonnull_then_index_ok() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(nullptr);
  *targets.data() = &target;
  targets[0]->use();
}

// --- copies ---
//
// The copy of a vector of class elements is made by the elements' copy
// constructors: the copy holds what they copy and shares nothing else with the
// source, so destroying the copy does not destroy what the source still owns.

void consume_by_value(std::vector<std::shared_ptr<Target>> targets);

struct Observer {
  Target* target = nullptr;
  Observer() = default;
  Observer(const Observer& other) : target(other.target) {}
  ~Observer() {}
};

void copied_observer_null_bad() {
  std::vector<Observer> observers(1);
  observers[0].target = nullptr;
  std::vector<Observer> copy(observers);
  copy[0].target->use();
}

void copied_observer_deleted_bad() {
  Target* target = new Target();
  std::vector<Observer> observers(1);
  observers[0].target = target;
  std::vector<Observer> copy(observers);
  delete target;
  for (const Observer& observer : copy) {
    observer.target->use();
  }
}

struct PointerRecord {
  Target* target;
  PointerRecord() : target(nullptr) {}
  PointerRecord(const PointerRecord& other) : target(other.target) {}
};

void copied_record_null_bad() {
  std::vector<PointerRecord> records(1);
  records[0].target = nullptr;
  std::vector<PointerRecord> copy(records);
  copy[0].target->use();
}

void copied_observer_at_unknown_index_null_bad(unsigned i) {
  if (i >= 2) {
    return;
  }
  std::vector<Observer> observers(2);
  observers[i].target = nullptr;
  std::vector<Observer> copy(observers);
  copy[i].target->use();
}

void copied_empty_shared_bad() {
  std::vector<std::shared_ptr<Target>> targets;
  targets.push_back(nullptr);
  std::vector<std::shared_ptr<Target>> copy(targets);
  copy[0]->use();
}

void shared_copy_destroyed_then_iterate_ok() {
  std::vector<std::shared_ptr<Target>> targets;
  targets.push_back(std::make_shared<Target>());
  consume_by_value(targets);
  for (auto& target : targets) {
    target->use();
  }
}

void shared_copy_destroyed_then_index_ok() {
  std::vector<std::shared_ptr<Target>> targets;
  targets.push_back(std::make_shared<Target>());
  consume_by_value(targets);
  targets[0]->use();
}

void source_cleared_then_iterate_copy_ok() {
  std::vector<std::shared_ptr<Target>> targets;
  targets.push_back(std::make_shared<Target>());
  std::vector<std::shared_ptr<Target>> copy = targets;
  targets.clear();
  for (auto& target : copy) {
    target->use();
  }
}

void source_null_after_copy_iterate_bad() {
  std::vector<std::shared_ptr<Target>> targets;
  targets.push_back(nullptr);
  consume_by_value(targets);
  for (auto& target : targets) {
    target->use();
  }
}

// Scalars are copied by value: the copy still has the source's elements.
void scalar_copy_null_bad() {
  std::vector<Target*> targets;
  targets.push_back(nullptr);
  std::vector<Target*> copy = targets;
  for (Target* target : copy) {
    target->use();
  }
}

// --- erase in another function ---
//
// The iterator passed to erase is invalid afterwards, also for the step that
// follows; the elements and iterators before the erased position stay valid.

std::vector<Target*>::iterator erase_at(std::vector<Target*>& targets,
                                        std::vector<Target*>::iterator at) {
  return targets.erase(at);
}

void erased_then_stepped_bad() {
  Target target;
  std::vector<Target*> targets{&target, nullptr, &target};
  for (auto it = targets.begin(); it != targets.end(); ++it) {
    if (*it == nullptr) {
      erase_at(targets, it);
      ++it;
      return;
    }
  }
}

void erased_iterator_used_bad() {
  Target target;
  std::vector<Target*> targets{&target, &target, &target};
  auto erased = targets.begin() + 1;
  erase_at(targets, erased);
  (*erased)->use();
}

// The same with the caller's vector, whose iterator positions are not recorded.
void erased_offset_position_then_stepped_latent(std::vector<Target*>& targets) {
  auto it = targets.begin() + 1;
  erase_at(targets, it);
  ++it;
}

void erased_offset_position_directly_then_stepped_bad(std::vector<Target*>& targets) {
  auto it = targets.begin() + 1;
  targets.erase(it);
  ++it;
}

void erase_then_clear(std::vector<Target*>& targets, std::vector<Target*>::iterator at) {
  targets.erase(at);
  targets.clear();
}

void erase_then_shrink(std::vector<Target*>& targets, std::vector<Target*>::iterator at) {
  targets.erase(at);
  targets.resize(1);
}

void erase_then_pop(std::vector<Target*>& targets, std::vector<Target*>::iterator at, bool twice) {
  targets.erase(at);
  targets.pop_back();
  if (twice) {
    targets.pop_back();
  }
}

void erase_nothing(std::vector<Target*>& targets, std::vector<Target*>::iterator at) {
  targets.erase(at, at);
}

// An element before the erased position survives the erase, not what follows it.
void kept_reference_after_erase_ok() {
  Target target;
  std::vector<Target*> targets{&target, &target, &target, &target};
  Target*& kept = targets[1];
  erase_at(targets, targets.begin() + 2);
  kept->use();
}

void kept_reference_after_erase_then_clear_bad() {
  Target target;
  std::vector<Target*> targets{&target, &target, &target, &target};
  Target*& kept = targets[1];
  erase_then_clear(targets, targets.begin() + 2);
  kept->use();
}

void kept_reference_after_erase_then_shrink_bad() {
  Target target;
  std::vector<Target*> targets{&target, &target, &target, &target};
  Target*& kept = targets[1];
  erase_then_shrink(targets, targets.begin() + 2);
  kept->use();
}

void kept_reference_after_erase_then_pop_ok() {
  Target target;
  std::vector<Target*> targets{&target, &target, &target, &target};
  Target*& kept = targets[1];
  erase_then_pop(targets, targets.begin() + 2, false);
  kept->use();
}

void kept_reference_after_erase_then_pops_bad() {
  Target target;
  std::vector<Target*> targets{&target, &target, &target, &target};
  Target*& kept = targets[1];
  erase_then_pop(targets, targets.begin() + 2, true);
  kept->use();
}

void kept_reference_after_erase_call_then_clear_bad() {
  Target target;
  std::vector<Target*> targets{&target, &target, &target, &target};
  Target*& kept = targets[1];
  erase_at(targets, targets.begin() + 2);
  targets.clear();
  kept->use();
}

void kept_across_empty_erase_ok() {
  Target target;
  std::vector<Target*> targets{&target, &target, &target, &target};
  auto kept = targets.begin() + 1;
  erase_nothing(targets, kept);
  (*kept)->use();
}

// A new iterator to where the erased one was is valid.
void fresh_iterator_after_erase_ok(std::vector<Target*>& targets) {
  if (targets.size() < 4) {
    return;
  }
  auto it = targets.begin() + 1;
  targets.erase(it);
  (*(targets.begin() + 1))->use();
}

void kept_before_erased_ok() {
  Target target;
  std::vector<Target*> targets{&target, &target, &target};
  auto kept = targets.begin() + 1;
  erase_at(targets, targets.begin() + 2);
  (*kept)->use();
}

void kept_before_erased_then_stepped_ok() {
  Target target;
  std::vector<Target*> targets{&target, &target, &target, &target};
  auto kept = targets.begin() + 1;
  erase_at(targets, targets.begin() + 3);
  ++kept;
  (*kept)->use();
}

// --- element models that iteration now reaches as indexing does ---
//
// Destroying an element of class type deletes it, and deletion considers that
// the deleted address may be null, which an element's address never is: the
// access to the element in the loop looks like a latent null dereference.
void FP_iterate_then_clear_owners_ok(std::vector<std::unique_ptr<Target>>& owners) {
  for (auto& owner : owners) {
    if (owner) {
      owner->use();
    }
  }
  owners.clear();
}

struct SharedHolder {
  std::shared_ptr<Target> target;
};

// The member may be empty, so this is a real null dereference when it is.
void push_shared_member_then_iterate_latent(SharedHolder& holder) {
  std::vector<std::shared_ptr<Target>> copy;
  copy.push_back(holder.target);
  for (auto& target : copy) {
    target->use();
  }
}

void push_shared_empty_member_then_iterate_bad() {
  SharedHolder holder;
  std::vector<std::shared_ptr<Target>> copy;
  copy.push_back(holder.target);
  for (auto& target : copy) {
    target->use();
  }
}

void push_shared_checked_member_then_iterate_ok(SharedHolder& holder) {
  if (!holder.target) {
    return;
  }
  std::vector<std::shared_ptr<Target>> copy;
  copy.push_back(holder.target);
  for (auto& target : copy) {
    target->use();
  }
}

} // namespace vector_iterator_index_read
