/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Pulse memoises a skipped const call as a function of its arguments' values.
// For a member call that is the receiver's address, which no write to the
// object changes: after a write to (or a reconstruction of) the receiver, the
// next call must not be assumed to return the first result.
// *_bad functions have a real null dereference; *_ok functions have none.

#include <vector>

// placement form, declared only
void* operator new(decltype(sizeof(0)), void* where) noexcept;
extern "C" void* memset(void* dest, int value, decltype(sizeof(0)) size);
extern "C" void* memcpy(void* dest, const void* src, decltype(sizeof(0)) size);

namespace pure_call_reuse {

struct Cell {
  long raw;
  long get() const; // declared only: a skipped pure call
  void put(long value) { raw = value; } // defined: a callee that writes
};

struct Pair {
  Cell left;
  Cell right;
  long sum() const; // declared only
};

struct Opaque {
  long raw;
  explicit Opaque(long value); // declared only: an unknown constructor
  long get() const; // declared only
};

void mutate(Cell& cell); // declared only: an unknown non-const call
void inspect(const Cell& cell); // declared only: an unknown const call

// --- writes between the two calls: each function reports ---

// a store into the receiver
int store_then_repeat_bad(Cell& cell) {
  if (cell.get() != 0) {
    return 0;
  }
  cell.raw = 1;
  int* pointer = nullptr;
  return cell.get() == 1 ? *pointer : 0;
}

// a store into a subobject of the receiver
int store_subobject_then_repeat_bad(Pair& pair) {
  if (pair.sum() != 0) {
    return 0;
  }
  pair.right.raw = 1;
  int* pointer = nullptr;
  return pair.sum() == 1 ? *pointer : 0;
}

// a store through a pointer to the receiver's field taken before the first call
int store_through_alias_bad(Cell& cell) {
  long* alias = &cell.raw;
  if (cell.get() != 0) {
    return 0;
  }
  *alias = 1;
  int* pointer = nullptr;
  return cell.get() == 1 ? *pointer : 0;
}

// a write done by a defined callee
int callee_write_then_repeat_bad(Cell& cell) {
  if (cell.get() != 0) {
    return 0;
  }
  cell.put(1);
  int* pointer = nullptr;
  return cell.get() == 1 ? *pointer : 0;
}

// a whole-object assignment
int assign_then_repeat_bad(Cell& cell, Cell other) {
  if (cell.get() != 0) {
    return 0;
  }
  cell = other;
  int* pointer = nullptr;
  return cell.get() == 1 ? *pointer : 0;
}

// a placement reconstruction initialised by stores (aggregate)
int reconstruct_aggregate_bad(Cell& cell) {
  if (cell.get() != 0) {
    return 0;
  }
  new (&cell) Cell{1};
  int* pointer = nullptr;
  return cell.get() == 1 ? *pointer : 0;
}

// a placement reconstruction by an unknown constructor (no store Pulse can see)
int reconstruct_unknown_ctor_bad(long seed) {
  Opaque value(seed);
  if (value.get() != 0) {
    return 0;
  }
  new (&value) Opaque(1);
  int* pointer = nullptr;
  return value.get() == 1 ? *pointer : 0;
}

// FN by design: an unknown non-const call between the two calls keeps the first
// result, so that skipped non-const observers (std::ref, out-of-line
// inspectors) do not lose their guards; same shape as
// FN_deref_dangerous_getter_after_change_bad in nullptr.cpp
int FN_unknown_mutator_then_repeat_bad(Cell& cell) {
  if (cell.get() != 0) {
    return 0;
  }
  mutate(cell);
  int* pointer = nullptr;
  return cell.get() == 1 ? *pointer : 0;
}

// --- nothing that changes the receiver between the two calls: no report ---

int nothing_between_ok(Cell& cell) {
  if (cell.get() != 0) {
    return 0;
  }
  int* pointer = nullptr;
  return cell.get() == 1 ? *pointer : 0;
}

int const_observer_between_ok(Cell& cell) {
  if (cell.get() != 0) {
    return 0;
  }
  inspect(cell);
  int* pointer = nullptr;
  return cell.get() == 1 ? *pointer : 0;
}

// the write comes before both calls: they still see the same object state
int store_before_both_ok(Cell& cell) {
  cell.raw = 1;
  if (cell.get() != 0) {
    return 0;
  }
  int* pointer = nullptr;
  return cell.get() == 1 ? *pointer : 0;
}

// a local initialised by stores before both calls
int local_init_then_repeat_ok(long seed) {
  Cell cell{seed};
  if (cell.get() != 0) {
    return 0;
  }
  int* pointer = nullptr;
  return cell.get() == 1 ? *pointer : 0;
}

// a store into a different object
int store_other_object_ok(Cell& cell) {
  Cell other{0};
  if (cell.get() != 0) {
    return 0;
  }
  other.raw = 1;
  int* pointer = nullptr;
  return cell.get() == 1 ? *pointer : 0;
}

// a store into a sibling subobject that the call's receiver does not contain
int store_sibling_subobject_ok(Pair& pair) {
  if (pair.left.get() != 0) {
    return 0;
  }
  pair.right.raw = 1;
  int* pointer = nullptr;
  return pair.left.get() == 1 ? *pointer : 0;
}

// --- reported without the memo: the dereference is reachable ---

// two receivers: the second result is not tied to the first
int distinct_receivers_bad(Cell& first, Cell& second) {
  if (first.get() != 0) {
    return 0;
  }
  int* pointer = nullptr;
  return second.get() == 1 ? *pointer : 0;
}

// a fresh object after the first one
int fresh_object_bad(Cell& cell, long seed) {
  if (cell.get() != 0) {
    return 0;
  }
  Cell other{seed};
  other.raw = 1;
  int* pointer = nullptr;
  return other.get() == 1 ? *pointer : 0;
}

// an unconditional null dereference after a write
int write_then_direct_null_bad(Cell& cell) {
  cell.raw = 1;
  int* pointer = nullptr;
  return *pointer;
}

// --- defined callees ---

struct Counter {
  long raw;
  long get() const; // declared only
  long put_then_get(long value) {
    raw = value;
    return get(); // made after the write: not the caller's earlier result
  }
};

// the callee's own call comes after its write, so it is not the caller's first
// result
int callee_write_then_get_bad(Counter& counter) {
  if (counter.get() != 0) {
    return 0;
  }
  int* pointer = nullptr;
  return counter.put_then_get(1) == 1 ? *pointer : 0;
}

void rebuild(Opaque& value) { new (&value) Opaque(1); }

// a defined callee reconstructs the object with an unknown constructor
int callee_reconstruct_unknown_ctor_bad(long seed) {
  Opaque value(seed);
  if (value.get() != 0) {
    return 0;
  }
  rebuild(value);
  int* pointer = nullptr;
  return value.get() == 1 ? *pointer : 0;
}

void mutate_through_wrapper(Cell& cell) { mutate(cell); }

// an unknown non-const call made inside a defined callee reaches this caller as
// a write
int wrapped_unknown_mutator_then_repeat_bad(Cell& cell) {
  if (cell.get() != 0) {
    return 0;
  }
  mutate_through_wrapper(cell);
  int* pointer = nullptr;
  return cell.get() == 1 ? *pointer : 0;
}

struct Slot {
  long state;
  int* data;
  long get() const; // declared only
  // tests the skipped call on the state it was called in, then writes the
  // object
  void clear_if_set() {
    if (get() != 0) {
      data = nullptr;
      state = 0;
    }
  }
};

// clear_if_set only clears data when get() != 0, which this caller has excluded
int callee_checks_then_writes_ok(long seed) {
  int value = 0;
  Slot slot{seed, &value};
  if (slot.get() != 0) {
    return 0;
  }
  slot.clear_if_set();
  return *slot.data;
}

// the same callee without the caller's test: data may be cleared
int callee_checks_then_writes_bad(long seed) {
  int value = 0;
  Slot slot{seed, &value};
  slot.clear_if_set();
  return *slot.data;
}

struct Holder {
  Cell cell;
  long pending;
  bool ready() const { return cell.get() != 0; }
};

// the store goes to a sibling of the subobject that the callee's skipped call
// reads
int ready_after_sibling_store_ok(Holder& holder) {
  if (!holder.ready()) {
    return 0;
  }
  holder.pending = 0;
  int* pointer = nullptr;
  return holder.ready() ? 0 : *pointer;
}

// --- limits ---

struct Indirect {
  long* target;
  long get() const; // declared only; reads *target
};

// FN: a write through a member pointer does not touch the object's own storage
int FN_store_through_member_pointer_then_repeat_bad(Indirect& indirect) {
  if (indirect.get() != 0) {
    return 0;
  }
  *indirect.target = 1;
  int* pointer = nullptr;
  return indirect.get() == 1 ? *pointer : 0;
}

struct Tracked {
  long stats;
  long open() const; // declared only; intended not to read stats
};

// FP: Pulse cannot see which fields a skipped call reads, so a write to any
// field of the receiver drops the first result
int FP_store_unread_field_then_repeat_ok(Tracked& tracked) {
  if (tracked.open() != 0) {
    return 0;
  }
  tracked.stats = tracked.stats + 1;
  int* pointer = nullptr;
  return tracked.open() == 1 ? *pointer : 0;
}

// storing back the value that the cell already holds does not change the object
int store_same_value_then_repeat_ok(Cell& cell) {
  long saved = cell.raw;
  if (cell.get() != 0) {
    return 0;
  }
  cell.raw = saved;
  int* pointer = nullptr;
  return cell.get() == 1 ? *pointer : 0;
}

// --- writes seen through the summaries of defined callees ---

bool write_then_get_in_array(Cell (&cells)[2]) {
  if (cells[0].get() != 0) {
    return false;
  }
  cells[0].raw = 1;
  return cells[0].get() == 1;
}

// the callee writes an array element that the caller checked; latent as the
// dereference depends on the callee's tests
int callee_write_array_element_bad(Cell (&cells)[2]) {
  if (cells[0].get() != 0) {
    return 0;
  }
  int* pointer = nullptr;
  return write_then_get_in_array(cells) ? *pointer : 0;
}

struct Assignable {
  Cell child;
  // declared only: copies child.raw
  Assignable& operator=(const Assignable& other);
};

void assign(Assignable& to, const Assignable& from) { to = from; }

// an unknown assignment of the whole object rewrites the subobject checked
// through a reference
int assign_alias_bad(Assignable& to, const Assignable& from) {
  Cell& child = to.child;
  if (child.get() != 0) {
    return 0;
  }
  to = from;
  int* pointer = nullptr;
  return child.get() == 1 ? *pointer : 0;
}

// the same assignment made by a defined callee that never reads the subobject
int callee_assign_alias_bad(Assignable& to, const Assignable& from) {
  Cell& child = to.child;
  if (child.get() != 0) {
    return 0;
  }
  assign(to, from);
  int* pointer = nullptr;
  return child.get() == 1 ? *pointer : 0;
}

void store_same_value(Cell& cell) { cell.raw = cell.raw; }

// the callee stores back the value that the cell holds
int callee_store_same_value_ok(Cell& cell) {
  if (cell.get() != 0) {
    return 0;
  }
  store_same_value(cell);
  int* pointer = nullptr;
  return cell.get() == 1 ? *pointer : 0;
}

void increment(Cell& cell) { cell.raw = cell.raw + 1; }

// the callee stores a new value
int callee_store_new_value_bad(Cell& cell) {
  if (cell.get() != 0) {
    return 0;
  }
  increment(cell);
  int* pointer = nullptr;
  return cell.get() == 1 ? *pointer : 0;
}

long generation;

struct Renewable {
  Renewable() { generation = 1; }
  long get() const; // declared only; reads generation
};

// the result is tested after a first renewal, so it is not the one at the start
bool renew_and_check(Renewable& renewable) {
  new (&renewable) Renewable;
  if (renewable.get() != 1) {
    return false;
  }
  new (&renewable) Renewable;
  return true;
}

int callee_renews_twice_bad(Renewable& renewable) {
  generation = 0;
  if (renewable.get() != 0) {
    return 0;
  }
  int* pointer = nullptr;
  return renew_and_check(renewable) ? *pointer : 0;
}

// the result is tested at the start, before the renewal
bool check_then_renew(Renewable& renewable) {
  if (renewable.get() == 0) {
    return false;
  }
  new (&renewable) Renewable;
  return true;
}

int callee_checks_then_renews_ok(Renewable& renewable) {
  if (renewable.get() != 0) {
    return 0;
  }
  int* pointer = nullptr;
  return check_then_renew(renewable) ? *pointer : 0;
}

// --- writes by models ---

int memset_receiver_bad(Cell& cell) {
  if (cell.get() != 1) {
    return 0;
  }
  memset(&cell, 0, sizeof(cell));
  int* pointer = nullptr;
  return cell.get() == 0 ? *pointer : 0;
}

int memcpy_over_receiver_bad(Cell& cell, const Cell& source) {
  if (cell.get() != 0) {
    return 0;
  }
  memcpy(&cell, &source, sizeof(cell));
  int* pointer = nullptr;
  return cell.get() == 1 ? *pointer : 0;
}

// --- unknown constructors and assignments ---

struct Observer {
  // declared only: reads the cell to initialise the observer
  explicit Observer(Cell* cell);
};

// the cell is an argument of the constructor, not the object it builds
int constructor_argument_ok(Cell& cell) {
  if (cell.get() != 0) {
    return 0;
  }
  Observer observer(&cell);
  int* pointer = nullptr;
  return cell.get() == 1 ? *pointer : 0;
}

struct Transfer {
  long raw;
  long get() const; // declared only
  // declared only: copies other.raw, which it does not change
  Transfer& operator=(Transfer& other);
};

// the source of an assignment is an argument, not the object the assignment
// rebuilds
int assignment_source_ok(Transfer& to, Transfer& from) {
  if (from.get() != 0) {
    return 0;
  }
  to = from;
  int* pointer = nullptr;
  return from.get() == 1 ? *pointer : 0;
}

void copy_through_wrapper(Transfer& to, Transfer& from) { to = from; }

// the same assignment made by a defined callee
int wrapped_assignment_source_ok(Transfer& to, Transfer& from) {
  if (&to == &from || from.get() != 0) {
    return 0;
  }
  copy_through_wrapper(to, from);
  int* pointer = nullptr;
  return from.get() == 1 ? *pointer : 0;
}

// control: the object it rebuilds
int wrapped_assignment_receiver_bad(Transfer& to, Transfer& from) {
  if (&to == &from || to.get() != 0) {
    return 0;
  }
  copy_through_wrapper(to, from);
  int* pointer = nullptr;
  return to.get() == 1 ? *pointer : 0;
}

// --- array elements given by results of skipped calls ---

unsigned slot(); // declared only: a skipped pure call

struct Indexed {
  long raw;
  int* data;
  long get() const; // declared only
};

int read_indexed(Indexed (&cells)[2]) { return *cells[slot()].data; }

// the callee reads the element that the caller knows to be cells[1]
int skipped_index_read_bad(Indexed (&cells)[2]) {
  if (slot() != 1) {
    return 0;
  }
  cells[1].data = nullptr;
  return read_indexed(cells);
}

void write_indexed(Indexed (&cells)[2]) { cells[slot()].raw += 1; }

// the callee writes the element that the caller checked
int skipped_index_write_bad(Indexed (&cells)[2]) {
  if (slot() != 1 || cells[1].get() != 0) {
    return 0;
  }
  write_indexed(cells);
  int* pointer = nullptr;
  return cells[1].get() == 1 ? *pointer : 0;
}

// the callee writes another element than the one the caller checked
int skipped_index_other_element_ok(Indexed (&cells)[2]) {
  if (slot() != 0 || cells[1].get() != 0) {
    return 0;
  }
  write_indexed(cells);
  int* pointer = nullptr;
  return cells[1].get() == 1 ? *pointer : 0;
}

// --- unknown calls made by defined callees ---

// tests the skipped call, then makes an unknown call on the cell
bool check_then_mutate(Cell& cell, long expected) {
  if (cell.get() != expected) {
    return false;
  }
  mutate(cell);
  return true;
}

// the callee's test is on the state the caller checked: it fails
int checked_before_wrapped_mutation_ok(Cell& cell) {
  if (cell.get() != 0) {
    return 0;
  }
  int* pointer = nullptr;
  return check_then_mutate(cell, 1) ? *pointer : 0;
}

// the callee's result is from before its unknown call, not after it
int checked_after_wrapped_mutation_bad(Cell& cell) {
  if (cell.get() != 0 || !check_then_mutate(cell, 0)) {
    return 0;
  }
  int* pointer = nullptr;
  return cell.get() == 1 ? *pointer : 0;
}

// --- stores by defined callees of the value the caller knows ---

void put_one(Cell& cell) { cell.raw = 1; }

int caller_knows_same_value_ok(Cell& cell) {
  cell.raw = 1;
  if (cell.get() != 1) {
    return 0;
  }
  put_one(cell);
  int* pointer = nullptr;
  return cell.get() != 1 ? *pointer : 0;
}

// control: another value
int caller_knows_different_value_bad(Cell& cell) {
  cell.raw = 0;
  if (cell.get() != 0) {
    return 0;
  }
  put_one(cell);
  int* pointer = nullptr;
  return cell.get() == 1 ? *pointer : 0;
}

// --- zero-byte fills and copies write nothing ---

int empty_memset_ok(Cell& cell) {
  if (cell.get() != 0) {
    return 0;
  }
  memset(&cell, 0, 0);
  int* pointer = nullptr;
  return cell.get() == 1 ? *pointer : 0;
}

int zero_size_memset_ok(Cell& cell) {
  decltype(sizeof(0)) size = 0;
  if (cell.get() != 0) {
    return 0;
  }
  memset(&cell, 1, size);
  int* pointer = nullptr;
  return cell.get() == 1 ? *pointer : 0;
}

void fill_nothing(Cell& cell) { memset(&cell, 1, (0)); }

int wrapped_empty_memset_ok(Cell& cell) {
  if (cell.get() != 0) {
    return 0;
  }
  fill_nothing(cell);
  int* pointer = nullptr;
  return cell.get() == 1 ? *pointer : 0;
}

int empty_memcpy_ok(Cell& cell, const Cell& source) {
  if (cell.get() != 0) {
    return 0;
  }
  memcpy(&cell, &source, 0);
  int* pointer = nullptr;
  return cell.get() == 1 ? *pointer : 0;
}

// --- modelled containers ---

// declared only: a skipped pure call, true when there are values
bool nonempty(const std::vector<int>& values);

int modeled_vector_clear_bad(std::vector<int>& values) {
  if (!nonempty(values)) {
    return 0;
  }
  values.clear();
  int* pointer = nullptr;
  return nonempty(values) ? 0 : *pointer;
}

void clear_values(std::vector<int>& values) { values.clear(); }

int wrapped_vector_clear_bad(std::vector<int>& values) {
  if (!nonempty(values)) {
    return 0;
  }
  clear_values(values);
  int* pointer = nullptr;
  return nonempty(values) ? 0 : *pointer;
}

// control: a model that only reads
int modeled_vector_read_ok(std::vector<int>& values) {
  if (!nonempty(values)) {
    return 0;
  }
  auto size = values.size();
  (void)size;
  int* pointer = nullptr;
  return nonempty(values) ? 0 : *pointer;
}

// --- results that a defined callee obtained after its unknown call ---

bool mutate_then_check(Cell& cell) {
  mutate(cell);
  if (cell.get() != 0) {
    return false;
  }
  return true;
}

// nothing changes the cell between the callee's call and the caller's
int checked_after_callee_mutation_ok(Cell& cell) {
  if (!mutate_then_check(cell)) {
    return 0;
  }
  int* pointer = nullptr;
  return cell.get() == 1 ? *pointer : 0;
}

bool wrapped_mutate_then_check(Cell& cell) { return mutate_then_check(cell); }

int checked_after_wrapped_callee_mutation_ok(Cell& cell) {
  if (!wrapped_mutate_then_check(cell)) {
    return 0;
  }
  int* pointer = nullptr;
  return cell.get() == 1 ? *pointer : 0;
}

// --- unknown effects that are not writes, in defined callees ---

void mutate_transfer(Transfer& transfer); // declared only

// the source of an assignment, then an unknown call on it
bool assign_check_then_mutate(Transfer& to, Transfer& from, long expected) {
  to = from;
  if (from.get() != expected) {
    return false;
  }
  mutate_transfer(from);
  return true;
}

// the callee's test is on the caller's state: it fails
int assigned_check_before_mutation_ok(Transfer& to, Transfer& from) {
  if (&to == &from || from.get() != 0) {
    return 0;
  }
  int* pointer = nullptr;
  return assign_check_then_mutate(to, from, 1) ? *pointer : 0;
}

unsigned pick_from(const Transfer& transfer); // declared only

int read_assigned(Transfer& to, Transfer& from, Indexed (&cells)[2]) {
  to = from;
  return *cells[pick_from(from)].data;
}

// the callee reads the element that the caller knows to be cells[1]
int assigned_index_read_bad(Transfer& to, Transfer& from, Indexed (&cells)[2]) {
  if (&to == &from || pick_from(from) != 1) {
    return 0;
  }
  cells[1].data = nullptr;
  return read_assigned(to, from, cells);
}

struct Buffer {
  long raw;
  long get() const; // declared only
  int* view(); // declared only
  const int* view() const; // declared only
};

void mutate_buffer(Buffer& buffer); // declared only

// a non-const call that has a const version, then an unknown call
bool view_check_then_mutate(Buffer& buffer, long expected) {
  (void)buffer.view();
  if (buffer.get() != expected) {
    return false;
  }
  mutate_buffer(buffer);
  return true;
}

int viewed_check_before_mutation_ok(Buffer& buffer) {
  if (buffer.get() != 0) {
    return 0;
  }
  int* pointer = nullptr;
  return view_check_then_mutate(buffer, 1) ? *pointer : 0;
}

unsigned pick_buffer(const Buffer& buffer); // declared only

int read_viewed(Buffer& buffer, Indexed (&cells)[2]) {
  (void)buffer.view();
  return *cells[pick_buffer(buffer)].data;
}

int viewed_index_read_bad(Buffer& buffer, Indexed (&cells)[2]) {
  if (pick_buffer(buffer) != 1) {
    return 0;
  }
  cells[1].data = nullptr;
  return read_viewed(buffer, cells);
}

} // namespace pure_call_reuse
