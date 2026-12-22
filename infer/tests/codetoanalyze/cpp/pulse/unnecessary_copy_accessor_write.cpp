/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <array>
#include <bitset>
#include <forward_list>
#include <string>
#include <utility>

// The element accessors of std::array, such as operator[], are not writes to
// the array, but a write to the element they return is: a copy modified that
// way is needed. What an element points to is not part of the array.
namespace unnecessary_copy_accessor_write {

int sink;

struct Inner {
  int x;
};

struct Cell {
  int v;
  Inner inner;
  void set(int x);
  int get() const;
};

struct Grid {
  std::array<Cell, 8> cells;
  std::string name;
};

void consume(const Grid& g);
void unknown();
void update(Cell& c);
void inspect(const Cell& c);

void set_through_accessor_ok(const Grid& w) {
  Grid k = w;
  k.cells[0].set(1);
  consume(k);
}

void store_through_accessor_ok(const Grid& w) {
  Grid k = w;
  k.cells.at(0).v = 1;
  consume(k);
}

void store_nested_field_through_accessor_ok(const Grid& w) {
  Grid k = w;
  k.cells[0].inner.x = 1;
  consume(k);
}

void store_through_data_ok(const Grid& w) {
  Grid k = w;
  k.cells.data()[3].v = 1;
  consume(k);
}

void store_through_kept_reference_ok(const Grid& w) {
  Grid k = w;
  Cell& c = k.cells.back();
  unknown();
  c.v = 1;
  consume(k);
}

// unknown code may write through a non-const reference it is given
void element_passed_to_unknown_ok(const Grid& w) {
  Grid k = w;
  update(k.cells.front());
  consume(k);
}

void write_first(Grid& g) { g.cells[0].v = 1; }

void callee_writes_element_ok(const Grid& w) {
  Grid k = w;
  write_first(k);
  consume(k);
}

// the source changes while the copy is alive, so the copy keeps the old value
void source_written_while_copy_alive_ok(Grid& w) {
  Grid k = w;
  w.cells[0].v = 1;
  consume(k);
}

// a swap exchanges the values of the elements, which stay in their arrays
void source_written_after_swap_ok(Grid& w, std::array<Cell, 8>& other) {
  Cell& c = w.cells[0];
  w.cells.swap(other);
  Grid k = w;
  c.v = 1;
  consume(k);
}

struct Matrix {
  std::array<std::array<int, 4>, 4> rows;
  std::string name;
};

void consume(const Matrix& m);

void nested_container_element_written_ok(const Matrix& w) {
  Matrix k = w;
  k.rows[1][2] = 3;
  consume(k);
}

void read_through_accessor_bad(const Grid& w) {
  Grid k = w;
  sink = k.cells[0].get();
  consume(k);
}

void read_fields_through_accessors_bad(const Grid& w) {
  Grid k = w;
  sink = k.cells.at(0).v + k.cells.data()[1].inner.x;
  consume(k);
}

void accessor_result_unused_bad(const Grid& w) {
  Grid k = w;
  (void)k.cells[0];
  consume(k);
}

void element_passed_to_unknown_as_const_bad(const Grid& w) {
  Grid k = w;
  inspect(k.cells[0]);
  consume(k);
}

void source_written_before_copy_bad(Grid& w) {
  w.cells[0].set(1);
  Grid k = w;
  consume(k);
}

void source_written_after_copy_gone_bad(Grid& w) {
  {
    Grid k = w;
    consume(k);
  }
  w.cells[0].set(1);
}

void other_object_written_bad(const Grid& w, Grid& other) {
  Grid k = w;
  other.cells[0].v = 1;
  consume(k);
}

void reference_written_after_copy_gone_bad(const Grid& w, Grid& other) {
  Cell& c = other.cells[0];
  {
    Grid k = w;
    consume(k);
  }
  c.v = 1;
}

int param_written_through_accessor_ok(Grid g) {
  g.cells[0].v = 1;
  return g.cells[1].v;
}

int param_read_through_accessor_bad(Grid g) { return g.cells[0].v; }

// binding a reference to an element writes nothing
void param_element_bound_to_rvalue_bad(Grid g) {
  auto&& alias = std::move(g.cells[0]);
  (void)alias;
  consume(g);
}

// an element that is a pointer: replacing it writes the container, writing
// what it points to does not, since the source points to the same object

struct Table {
  std::array<Cell*, 2> entries;
  std::string name;
};

void consume(const Table& t);

void pointer_element_replaced_ok(const Table& w, Cell* replacement) {
  Table k = w;
  k.entries[0] = replacement;
  consume(k);
}

void pointee_of_element_written_bad(const Table& w) {
  Table k = w;
  k.entries[0]->v = 7;
  consume(k);
}

void param_pointee_of_element_written_bad(Table t) {
  t.entries[0]->v = 7;
  consume(t);
}

void param_pointer_element_bound_to_rvalue_bad(Table t) {
  auto&& alias = std::move(t.entries[0]);
  (void)alias;
  consume(t);
}

// a user accessor defined elsewhere may return storage the object does not
// own, whatever its const overload does

class Handle {
 public:
  Handle(const Handle& other);
  Cell& state();
  Cell& state() const { return *shared_; }
  Cell& selected(int index = 0);
  Cell& selected() const { return *shared_; }

 private:
  Cell* shared_;
  std::string name_;
};

void consume(const Handle& h);

void shared_state_written_bad(Handle h) {
  h.state().v = 7;
  consume(h);
}

void same_name_accessor_written_bad(Handle h) {
  h.selected().v = 7;
  consume(h);
}

class Cells {
 public:
  Cells(const Cells& other);
  Cell& at(int i);
  const Cell& at(int i) const { return cells_[i]; }

 private:
  Cell cells_[8];
};

void consume(const Cells& c);

// KNOWN LIMITATION: nothing says this accessor returns the object's own cells
void FP_user_accessor_written_ok(const Cells& w) {
  Cells k = w;
  k.at(0).v = 1;
  consume(k);
}

// a list node can change owners while references to it stay valid, so writing
// it after a transfer does not write the source of the copy

struct Chain {
  std::forward_list<Cell> cells;
  std::string name;
};

void consume(const Chain& c);

void swapped_list_element_written_bad(Chain& w) {
  Cell& c = w.cells.front();
  std::forward_list<Cell> owner;
  w.cells.swap(owner);
  Chain k = w;
  c.v = 1;
  inspect(owner.front());
  consume(k);
}

void moved_list_element_written_bad(Chain& w) {
  Cell& c = w.cells.front();
  std::forward_list<Cell> owner(std::move(w.cells));
  Chain k = w;
  c.v = 1;
  inspect(owner.front());
  consume(k);
}

void spliced_list_element_written_bad(Chain& w) {
  Cell& c = w.cells.front();
  std::forward_list<Cell> owner;
  owner.splice_after(owner.before_begin(), w.cells);
  Chain k = w;
  c.v = 1;
  inspect(owner.front());
  consume(k);
}

// KNOWN LIMITATION: only the elements of std::array are tracked
void FP_list_element_written_while_copy_alive_ok(Chain& w) {
  Cell& c = w.cells.front();
  Chain k = w;
  c.v = 1;
  consume(k);
}

// the shapes this was found on

struct Lanes {
  std::array<std::bitset<64>, 4> bits;
  std::string name;
};

void consume(const Lanes& lanes);

void array_element_set_ok(const Lanes& w) {
  Lanes k = w;
  k.bits[0].set(3);
  consume(k);
}

void array_element_assigned_ok(const Lanes& w) {
  Lanes k = w;
  k.bits[1] = std::bitset<64>(1);
  consume(k);
}

void array_at_set_ok(const Lanes& w) {
  Lanes k = w;
  k.bits.at(1).set(2);
  consume(k);
}

void array_front_reset_ok(const Lanes& w) {
  Lanes k = w;
  k.bits.front().reset();
  consume(k);
}

void consume_names(const std::array<std::string, 2>& names);

void array_of_strings_appended_ok(const std::array<std::string, 2>& w) {
  std::array<std::string, 2> a = w;
  a[0].append("x");
  consume_names(a);
}

void array_element_read_bad(const Lanes& w) {
  Lanes k = w;
  sink = static_cast<int>(k.bits[0].count());
  consume(k);
}

void array_accessor_result_unused_bad(const Lanes& w) {
  Lanes k = w;
  (void)k.bits[2];
  consume(k);
}

// a write to an element initializes nothing else in the object

struct Slots {
  std::array<int, 2> slots;
  int count;
  Slots() {}
};

void write_first_slot(Slots& s) { s.slots[0] = 1; }

int sibling_read_after_callee_wrote_slot_bad() {
  Slots s;
  write_first_slot(s);
  return s.count;
}

// KNOWN LIMITATION: the accessor is an unknown call, which initializes the
// whole array
int FN_untouched_slot_read_after_callee_wrote_other_bad() {
  Slots s;
  write_first_slot(s);
  return s.slots[1];
}

} // namespace unnecessary_copy_accessor_write
