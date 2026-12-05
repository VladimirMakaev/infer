/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdio>
#include <cstdlib>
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
// Indexing, at() and front() read the element push_back stored. An iterator
// reads a different cell, so a stored null read back through begin(), a
// range-for, an iterator loop or ++ is missed; those cases are FN_ here.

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

void FN_scalar_begin_null_bad() {
  std::vector<Target*> targets;
  targets.push_back(nullptr);
  auto it = targets.begin();
  (*it)->use();
}

void FN_scalar_range_for_null_bad() {
  std::vector<Target*> targets;
  targets.push_back(nullptr);
  for (Target* target : targets) {
    target->use();
  }
}

void FN_scalar_iterator_loop_null_bad() {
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

// --- traversal: the index has to follow ++ and -- ---

void FN_traversal_second_element_null_bad() {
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
// An iterator reads and writes a different cell from indexing, at() and
// front(), so a value written through one is not seen through the other: a
// null overwritten through an iterator is still reported through the index
// (FP_), and a null written through one and read through the other is missed
// (FN_).

void FP_iterator_write_nonnull_then_index_ok() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(nullptr);
  *targets.begin() = &target;
  targets[0]->use();
}

void FP_iterator_write_nonnull_then_at_ok() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(nullptr);
  auto it = targets.begin();
  *it = &target;
  targets.at(0)->use();
}

void FP_iterator_write_nonnull_then_front_ok() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(nullptr);
  *targets.begin() = &target;
  targets.front()->use();
}

void FN_iterator_write_null_then_index_bad() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(&target);
  *targets.begin() = nullptr;
  targets[0]->use();
}

void FN_index_write_null_then_iterate_bad() {
  Target target;
  std::vector<Target*> targets;
  targets.push_back(&target);
  targets[0] = nullptr;
  (*targets.begin())->use();
}

// --- a deleted pointee: which object an element points to, not only nullness ---
//
// Indexing reads the pointer push_back stored, so a use of its deleted pointee
// is reported. An iterator reads a different cell, so the same use through
// begin() is missed (FN_).

int index_deleted_element_bad() {
  std::vector<int*> pointers;
  int* value = new int(42);
  pointers.push_back(value);
  delete value;
  return *pointers[0];
}

int FN_iterator_deleted_element_bad() {
  std::vector<int*> pointers;
  int* value = new int(42);
  pointers.push_back(value);
  delete value;
  return **pointers.begin();
}

int iterator_live_element_ok() {
  std::vector<int*> pointers;
  int value = 42;
  pointers.push_back(&value);
  return **pointers.begin();
}

// --- every report that depends on the element an iterator reads ---
//
// The same cell mismatch applies to anything the analysis knows about an
// element: its pointee's lifetime, its value, and the resource it owns. Each
// iterator case below has an indexed control that reads the stored element.

// The pointee freed or deleted, then used through the iterator (FN_).

int index_freed_element_bad() {
  std::vector<int*> pointers;
  int* value = static_cast<int*>(std::malloc(sizeof(int)));
  if (!value) {
    return 0;
  }
  *value = 42;
  pointers.push_back(value);
  std::free(value);
  return *pointers[0];
}

int FN_iterator_freed_element_bad() {
  std::vector<int*> pointers;
  int* value = static_cast<int*>(std::malloc(sizeof(int)));
  if (!value) {
    return 0;
  }
  *value = 42;
  pointers.push_back(value);
  std::free(value);
  return **pointers.begin();
}

void index_double_delete_bad() {
  std::vector<int*> pointers;
  int* value = new int(42);
  pointers.push_back(value);
  delete value;
  delete pointers[0];
}

void FN_iterator_double_delete_bad() {
  std::vector<int*> pointers;
  int* value = new int(42);
  pointers.push_back(value);
  delete value;
  delete *pointers.begin();
}

void index_double_free_bad() {
  std::vector<void*> pointers;
  void* value = std::malloc(8);
  pointers.push_back(value);
  std::free(value);
  std::free(pointers[0]);
}

void FN_iterator_double_free_bad() {
  std::vector<void*> pointers;
  void* value = std::malloc(8);
  pointers.push_back(value);
  std::free(value);
  std::free(*pointers.begin());
}

void FN_iterator_arrow_deleted_element_bad() {
  std::vector<Target*> targets;
  Target* target = new Target();
  targets.push_back(target);
  delete target;
  (*targets.begin())->use();
}

int FN_range_for_deleted_element_bad() {
  std::vector<int*> pointers;
  int* value = new int(42);
  pointers.push_back(value);
  delete value;
  int sum = 0;
  for (int* pointer : pointers) {
    sum += *pointer;
  }
  return sum;
}

int FN_end_step_back_deleted_element_bad() {
  std::vector<int*> pointers;
  int* value = new int(42);
  pointers.push_back(value);
  delete value;
  auto it = pointers.end();
  --it;
  return **it;
}

// Deleted or freed through the iterator, then used through the index: the
// deletion is lost, so the use is missed and the allocation reported leaked
// instead (FN_, with a MEMORY_LEAK row).

int index_delete_then_index_read_bad() {
  std::vector<int*> pointers;
  pointers.push_back(new int(42));
  delete pointers[0];
  return *pointers[0];
}

int FN_iterator_delete_then_index_read_bad() {
  std::vector<int*> pointers;
  pointers.push_back(new int(42));
  delete *pointers.begin();
  return *pointers[0];
}

int index_free_then_index_read_bad() {
  std::vector<int*> pointers;
  int* value = static_cast<int*>(std::malloc(sizeof(int)));
  if (!value) {
    return 0;
  }
  *value = 42;
  pointers.push_back(value);
  std::free(pointers[0]);
  return *pointers[0];
}

int FN_iterator_free_then_index_read_bad() {
  std::vector<int*> pointers;
  int* value = static_cast<int*>(std::malloc(sizeof(int)));
  if (!value) {
    return 0;
  }
  *value = 42;
  pointers.push_back(value);
  std::free(*pointers.begin());
  return *pointers[0];
}

// Other values read through the iterator (FN_).

int index_constant_address_bad() {
  std::vector<int*> pointers;
  pointers.push_back(reinterpret_cast<int*>(42));
  return *pointers[0];
}

int FN_iterator_constant_address_bad() {
  std::vector<int*> pointers;
  pointers.push_back(reinterpret_cast<int*>(42));
  return **pointers.begin();
}

int index_unique_ptr_null_bad() {
  std::vector<std::unique_ptr<int>> owners;
  owners.push_back(std::unique_ptr<int>(nullptr));
  return *owners[0];
}

int FN_iterator_unique_ptr_null_bad() {
  std::vector<std::unique_ptr<int>> owners;
  owners.push_back(std::unique_ptr<int>(nullptr));
  return **owners.begin();
}

// Released through the iterator: the release is lost, so the allocation or
// the file is reported leaked (FP_), whichever way the iterator got there. A
// range-for that deletes every element stays silent.

void delete_through_index_ok() {
  std::vector<int*> pointers;
  pointers.push_back(new int(42));
  delete pointers[0];
}

void FP_delete_through_iterator_ok() {
  std::vector<int*> pointers;
  pointers.push_back(new int(42));
  delete *pointers.begin();
}

void free_through_index_ok() {
  std::vector<void*> pointers;
  pointers.push_back(std::malloc(8));
  std::free(pointers[0]);
}

void FP_free_through_iterator_ok() {
  std::vector<void*> pointers;
  pointers.push_back(std::malloc(8));
  std::free(*pointers.begin());
}

void fclose_through_index_ok() {
  std::vector<FILE*> files;
  FILE* file = std::fopen("data", "r");
  if (!file) {
    return;
  }
  files.push_back(file);
  std::fclose(files[0]);
}

void FP_fclose_through_iterator_ok() {
  std::vector<FILE*> files;
  FILE* file = std::fopen("data", "r");
  if (!file) {
    return;
  }
  files.push_back(file);
  std::fclose(*files.begin());
}

void FP_delete_through_cbegin_ok() {
  std::vector<int*> pointers;
  pointers.push_back(new int(42));
  delete *pointers.cbegin();
}

void FP_delete_through_incremented_iterator_ok() {
  int value = 0;
  std::vector<int*> pointers;
  pointers.push_back(&value);
  pointers.push_back(new int(42));
  auto it = pointers.begin();
  ++it;
  delete *it;
}

void FP_delete_through_begin_plus_one_ok() {
  int value = 0;
  std::vector<int*> pointers;
  pointers.push_back(&value);
  pointers.push_back(new int(42));
  delete *(pointers.begin() + 1);
}

void FP_delete_through_end_step_back_ok() {
  std::vector<int*> pointers;
  pointers.push_back(new int(42));
  auto it = pointers.end();
  --it;
  delete *it;
}

void FP_delete_through_end_minus_one_ok() {
  std::vector<int*> pointers;
  pointers.push_back(new int(42));
  delete *(pointers.end() - 1);
}

void range_for_delete_ok() {
  std::vector<int*> pointers;
  pointers.push_back(new int(42));
  for (int* pointer : pointers) {
    delete pointer;
  }
}

// A branch the stored value excludes is explored through the iterator (FP_).

void index_value_excluded_branch_ok() {
  std::vector<int> values;
  values.push_back(42);
  if (values[0] != 42) {
    int* p = nullptr;
    *p = 1;
  }
}

void FP_iterator_value_excluded_branch_ok() {
  std::vector<int> values;
  values.push_back(42);
  if (*values.begin() != 42) {
    int* p = nullptr;
    *p = 1;
  }
}

void index_pointer_excluded_branch_ok() {
  int value = 0;
  std::vector<int*> pointers;
  pointers.push_back(&value);
  if (pointers[0] != &value) {
    int* p = nullptr;
    *p = 1;
  }
}

void FP_iterator_pointer_excluded_branch_ok() {
  int value = 0;
  std::vector<int*> pointers;
  pointers.push_back(&value);
  if (*pointers.begin() != &value) {
    int* p = nullptr;
    *p = 1;
  }
}

} // namespace vector_iterator_index_read
