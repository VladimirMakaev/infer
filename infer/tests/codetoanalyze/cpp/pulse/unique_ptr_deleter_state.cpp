/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
#include <utility>

namespace unique_ptr_deleter_state {

// A deleter that also records how many elements the array it frees has.
struct CountingDeleter {
  unsigned count = 0;
  CountingDeleter() = default;
  explicit CountingDeleter(unsigned n) : count(n) {}
  void operator()(int* p) const { delete[] p; }
};

// The same, with a user-provided default constructor.
struct SizedDeleter {
  unsigned size;
  SizedDeleter() : size(0) {}
  void operator()(int* p) const { delete[] p; }
};

// A default constructor that claims elements the null pointer does not have.
struct PresetDeleter {
  unsigned count;
  PresetDeleter() : count(2) {}
  void operator()(int* p) const { delete[] p; }
};

struct StatelessDeleter {
  void operator()(int* p) const { delete p; }
};

struct Table {
  std::unique_ptr<int[], CountingDeleter> slots;
  unsigned slot_count() const { return slots.get_deleter().count; }
  void clear_slots() {
    for (unsigned i = 0; i < slot_count(); ++i) {
      slots[i] = 0;
    }
  }
};

int default_constructed_table_guarded_write_ok() {
  Table t;
  if (t.slot_count() != 0) {
    t.slots[0] = 1;
  }
  return 0;
}

int default_constructed_table_cleared_ok() {
  Table t;
  t.clear_slots();
  return 0;
}

int default_constructed_sized_guarded_write_ok() {
  std::unique_ptr<int[], SizedDeleter> slots;
  if (slots.get_deleter().size != 0) {
    slots[0] = 1;
  }
  return 0;
}

int default_constructed_preset_guarded_write_bad() {
  std::unique_ptr<int[], PresetDeleter> slots;
  if (slots.get_deleter().count != 0) {
    slots[0] = 1;
  }
  return 0;
}

int null_with_counting_deleter_bad() {
  std::unique_ptr<int[], CountingDeleter> slots(nullptr, CountingDeleter(4));
  if (slots.get_deleter().count != 0) {
    slots[0] = 1;
  }
  return 0;
}

int default_constructed_stateless_deref_bad() {
  std::unique_ptr<int, StatelessDeleter> p;
  return *p;
}

// Only a constructor that depends on nothing outside the deleter is run: one that reads a global,
// or reads through a reference it is given, leaves the deleter as unknown as before.
unsigned g_count;

struct GlobalCountDeleter {
  unsigned count;
  GlobalCountDeleter() : count(g_count) {}
  void operator()(int* p) const { delete[] p; }
};

int global_count_guarded_write_bad() {
  std::unique_ptr<int[], GlobalCountDeleter> slots;
  if (slots.get_deleter().count != 0) {
    slots[0] = 1;
  }
  return 0;
}

struct Counter {
  unsigned value;
  explicit Counter(const unsigned& from) : value(from) {}
};

struct ReferenceCountDeleter {
  Counter counter;
  ReferenceCountDeleter() : counter(g_count) {}
  void operator()(int* p) const { delete[] p; }
};

int reference_count_guarded_write_bad() {
  std::unique_ptr<int[], ReferenceCountDeleter> slots;
  if (slots.get_deleter().counter.value != 0) {
    slots[0] = 1;
  }
  return 0;
}

// Value-initialization zeroes a member that no constructor initializes, and a constructor whose
// only parameter has a default argument is also a default constructor: neither is modelled.
struct UninitializedCount {
  unsigned count;
  void operator()(int* p) const { delete[] p; }
};

int FP_value_initialized_count_guarded_write_ok() {
  std::unique_ptr<int[], UninitializedCount> slots;
  if (slots.get_deleter().count != 0) {
    slots[0] = 1;
  }
  return 0;
}

struct DefaultArgumentCount {
  unsigned count;
  explicit DefaultArgumentCount(unsigned n = 0) : count(n) {}
  void operator()(int* p) const { delete[] p; }
};

int FP_default_argument_count_guarded_write_ok() {
  std::unique_ptr<int[], DefaultArgumentCount> slots;
  if (slots.get_deleter().count != 0) {
    slots[0] = 1;
  }
  return 0;
}

// A deleter moved or swapped in brings its values with it.
int swapped_counted_null_bad() {
  std::unique_ptr<int[], CountingDeleter> lhs;
  std::unique_ptr<int[], CountingDeleter> rhs;
  rhs.get_deleter().count = 1;
  lhs.swap(rhs);
  if (lhs.get_deleter().count != 0) {
    lhs[0] = 1;
  }
  return 0;
}

int move_assigned_counted_null_bad() {
  std::unique_ptr<int[], CountingDeleter> lhs;
  std::unique_ptr<int[], CountingDeleter> rhs(nullptr, CountingDeleter(1));
  lhs = std::move(rhs);
  if (lhs.get_deleter().count != 0) {
    lhs[0] = 1;
  }
  return 0;
}

// A swap through std::swap exchanges the deleters' values, whether the program stored them or the
// constructor set them.
int stored_count_swapped_away_bad() {
  std::unique_ptr<int[], CountingDeleter> lhs;
  std::unique_ptr<int[], CountingDeleter> rhs;
  lhs.get_deleter().count = 2;
  lhs.swap(rhs);
  if (lhs.get_deleter().count != 2) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int checked_count_after_swap_ok() {
  std::unique_ptr<int[], CountingDeleter> lhs;
  std::unique_ptr<int[], CountingDeleter> rhs;
  if (lhs.get_deleter().count != 0 || rhs.get_deleter().count != 0) {
    return 0;
  }
  std::swap(lhs, rhs);
  if (lhs.get_deleter().count != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// The same holds for a member constructed by the constructor of the enclosing class.
int table_swapped_counted_null_bad() {
  Table t;
  std::unique_ptr<int[], CountingDeleter> other(nullptr, CountingDeleter(1));
  t.slots.swap(other);
  if (t.slot_count() != 0) {
    t.slots[0] = 1;
  }
  return 0;
}

// A swap that argument-dependent lookup finds is not modelled: what the constructor set is
// forgotten, and what the program stored is kept.
namespace adl {
struct TaggedDeleter {
  unsigned count = 0;
  unsigned swaps = 0;
  void operator()(int* p) const { delete[] p; }
};

void swap(TaggedDeleter& lhs, TaggedDeleter& rhs) noexcept {
  ++lhs.swaps;
  ++rhs.swaps;
}
} // namespace adl

int adl_swap_counted_null_bad() {
  std::unique_ptr<int[], adl::TaggedDeleter> lhs;
  std::unique_ptr<int[], adl::TaggedDeleter> rhs;
  lhs.swap(rhs);
  if (lhs.get_deleter().swaps != 0) {
    lhs[0] = 1;
  }
  return 0;
}

int adl_swap_keeps_stored_count_ok() {
  std::unique_ptr<int[], adl::TaggedDeleter> lhs;
  std::unique_ptr<int[], adl::TaggedDeleter> rhs;
  lhs.get_deleter().count = 2;
  lhs.swap(rhs);
  if (lhs.get_deleter().count != 2) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// Releasing does not touch the deleter, nor does a reset whose deleter, if it runs, only frees.
int checked_count_after_reset_ok() {
  std::unique_ptr<int[], CountingDeleter> slots;
  slots.reset(new int[1]);
  if (slots.get_deleter().count != 0) {
    return 0;
  }
  slots.reset(new int[2]);
  delete[] slots.release();
  if (slots.get_deleter().count != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// A deleter that records what it frees may change when a reset runs it.
struct RecordingDeleter {
  unsigned freed = 0;
  void operator()(int* p) {
    ++freed;
    delete[] p;
  }
};

int recorded_free_after_reset_bad() {
  std::unique_ptr<int[], RecordingDeleter> slots;
  slots.reset(new int[1]);
  slots.reset();
  if (slots.get_deleter().freed != 0) {
    slots[0] = 1;
  }
  return 0;
}

// A callee that changes the deleter in a way that is not modelled flags it, and its caller then
// forgets what the constructor set, before another callee reads it.
struct MarksSource {
  unsigned count = 0;
  MarksSource() = default;
  MarksSource(MarksSource&& other) noexcept : count(other.count) { other.count = 1; }
  void operator()(int* p) const { delete[] p; }
};

void move_from(std::unique_ptr<int[], MarksSource>& from) {
  std::unique_ptr<int[], MarksSource> to(std::move(from));
}

unsigned count_of(const std::unique_ptr<int[], MarksSource>& slots) {
  return slots.get_deleter().count;
}

int callee_reads_after_callee_move_bad() {
  std::unique_ptr<int[], MarksSource> slots;
  move_from(slots);
  if (count_of(slots) != 0) {
    slots[0] = 1;
  }
  return 0;
}

} // namespace unique_ptr_deleter_state
