/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <map>
#include <memory>
#include <new>
#include <unordered_map>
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
// Indexing, at() and front() read the element push_back stored. An iterator
// derived from begin() reads the same element, so a stored null read back
// through begin(), a range-for, an iterator loop or ++ is reported too.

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

// --- traversal: the index has to follow ++, --, offsets and copies ---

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

void begin_offset_null_bad() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(&target);
  targets.push_back(nullptr);
  auto it = targets.begin() + 1;
  (*it)->use();
}

void next_of_begin_null_bad() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(&target);
  targets.push_back(nullptr);
  auto it = std::next(targets.begin());
  (*it)->use();
}

void copy_write_null_then_original_bad() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(&target);
  auto it = targets.begin();
  auto copy = it;
  *copy = nullptr;
  (*it)->use();
}

// --- a callee that moves or reassigns the caller's iterator ---
//
// The element number belongs to the position it was computed for. A step, an
// offset or an assignment in a callee leaves the caller an iterator read by its
// position again, never the old number with the new position, so a write
// through it cannot land on another element. The same steps in the caller
// itself keep the number.

using Targets = std::vector<Target*>;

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
//
// A callee reaches the element through the iterator's position, and that
// position keys the same element cell the caller's own accesses use. A value
// written on either side is seen on the other, and two iterators at the same
// position share the element however each of them got there.

Target* read_through_reference(const Targets::iterator& it) { return *it; }

Target* read_through_value(Targets::iterator it) { return *it; }

void write_through_reference(Targets::iterator& it, Target* value) { *it = value; }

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

// A callee's write through an iterator the caller has not dereferenced yet
// lands in the cell the position keys, which indexing does not read.
void FN_helper_write_then_index_bad() {
  Target target;
  Targets targets{&target};
  auto it = targets.begin();
  write_through_reference(it, nullptr);
  targets[0]->use();
}

// A copy of the vector made and destroyed while the iterator is live leaves
// the iterator and its element alone.
void copy_destroyed_keeps_iterator_ok() {
  Target target;
  Targets targets{&target};
  auto it = targets.begin();
  { Targets copy = targets; }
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
// An iterator derived from begin() and indexing, at() and front() read and
// write the same element, so a value written through one is seen through the
// other.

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

// --- iterators that do not come from begin() ---
//
// A write through begin() reaches element 0 only, so the null at index 1 is
// still reported.
void begin_write_keeps_other_element_null_bad() {
  Target target;
  Target other;
  std::vector<Target*> targets = {&target, nullptr};
  *targets.begin() = &other;
  targets[1]->use();
}

// Only iterators derived from begin() carry an element number. One from end()
// or from std::find still reads a cell of its own, so the null element is
// missed there.
void FN_end_decrement_null_back_bad() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(&target);
  targets.push_back(nullptr);
  auto it = targets.end();
  --it;
  (*it)->use();
}

void FN_find_result_null_bad() {
  std::vector<Target*> targets;
  targets.push_back(nullptr);
  auto it = std::find(targets.begin(), targets.end(), nullptr);
  if (it != targets.end()) {
    (*it)->use();
  }
}

// --- elements the model writes itself, read back through begin() ---
//
// A copy of map entries cleared before the copy is iterated: the reads through
// the iterator see the entries the copy loop pushed, and a cleared map pushes
// none, so stopping after a clear reports nothing. The shutdown methods alone
// may get a latent null, a real one: an entry may hold a null pipe.

struct Pipe {
  int fd;
  void close() { fd = -1; }
};

struct Entry {
  std::shared_ptr<Pipe> pipe;
};

struct MapServer {
  std::map<int, std::shared_ptr<Entry>> map_;
  void shutdown() {
    std::vector<std::shared_ptr<Pipe>> copy;
    for (auto& e : map_)
      copy.push_back(e.second->pipe);
    map_.clear();
    for (auto& p : copy)
      p->close();
  }
  void stop_after_clear() {
    map_.clear();
    shutdown();
  }
};

struct HashServer {
  std::unordered_map<int, std::shared_ptr<Entry>> map_;
  void shutdown() {
    std::vector<std::shared_ptr<Pipe>> copy;
    for (auto& e : map_)
      copy.push_back(e.second->pipe);
    map_.clear();
    for (auto& p : copy)
      p->close();
  }
  void stop_after_clear() {
    map_.clear();
    shutdown();
  }
};

struct RawServer {
  std::map<int, Pipe*> map_;
  void shutdown() {
    std::vector<Pipe*> copy;
    for (auto& e : map_)
      copy.push_back(e.second);
    map_.clear();
    for (auto* p : copy)
      p->close();
  }
  void stop_after_clear() {
    map_.clear();
    shutdown();
  }
};

void map_server_after_clear_ok(MapServer& s) { s.stop_after_clear(); }

void hash_server_after_clear_ok(HashServer& s) { s.stop_after_clear(); }

void raw_server_after_clear_ok(RawServer& s) { s.stop_after_clear(); }

} // namespace vector_iterator_index_read
