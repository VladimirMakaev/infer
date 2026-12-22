/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <array>
#include <bitset>
#include <string>

// std::array's reference accessors (operator[], at, front, back) on an array
// the procedure owns name the element's cell: a fact proved through one access
// holds at the next, and a write through an element is a write to the array.
// Before, every accessor call returned a fresh value. Arrays reached from the
// caller, elements of non-class type and the pointer accessors (data, begin,
// end) keep the unmodelled behaviour; see StdArray in PulseModelsCpp.ml.

namespace std_array_element_identity {

struct Async {
  int data_[8];
  unsigned read_;
  unsigned write_;
  const int* front() const {
    return read_ != write_ ? &data_[read_] : nullptr;
  }
};

struct State {
  Async async;
  bool allowance;
};

struct Holder {
  int* p;
};

int sink;

// ---------------------------------------------------------------------------
// owned arrays: two accesses of one element name one cell. Each of these was
// reported before, because the second access returned a new value.
// ---------------------------------------------------------------------------

int copy_field_identity_ok(const std::array<State, 4>& in) {
  std::array<State, 4> st = in;
  if (st[0].allowance) {
    if (!st[0].allowance) {
      int* q = nullptr;
      return *q;
    }
  }
  return 0;
}

int copy_guard_ok(const std::array<State, 4>& in) {
  std::array<State, 4> st = in;
  if (st[0].async.front()) {
    sink = *st[0].async.front();
  }
  return sink;
}

int copy_loop_guard_ok(const std::array<State, 4>& in) {
  std::array<State, 4> st = in;
  for (unsigned r = 0; r < 4; r++) {
    if (st[r].async.front()) {
      sink = *st[r].async.front();
    }
  }
  return sink;
}

int copy_front_then_at_ok(const std::array<State, 4>& in) {
  std::array<State, 4> st = in;
  if (st.front().async.front()) {
    sink = *st.at(0).async.front();
  }
  return sink;
}

int copy_back_then_subscript_ok(const std::array<State, 4>& in) {
  std::array<State, 4> st = in;
  if (st.back().async.front()) {
    sink = *st[3].async.front();
  }
  return sink;
}

// ---------------------------------------------------------------------------
// true positives on owned arrays, reported before and after
// ---------------------------------------------------------------------------

int copy_unguarded_bad(const std::array<State, 4>& in) {
  std::array<State, 4> st = in;
  return *st[0].async.front();
}

int copy_wrong_index_bad(const std::array<State, 4>& in) {
  std::array<State, 4> st = in;
  if (st[0].async.front()) {
    sink = *st[1].async.front();
  }
  return sink;
}

// a null stored through an owned element reaches the read: not reported before
int null_member_through_element_bad() {
  int value = 1;
  std::array<Holder, 2> a{};
  a[0].p = &value;
  a[1].p = nullptr;
  return *a[1].p;
}

// at() returns only for an index below the extent: past it, it throws, so the
// dereference is unreachable (reported before)
int at_past_extent_does_not_return_ok() {
  std::array<Holder, 3> a{};
  (void)a.at(3);
  int* null = nullptr;
  return *null;
}

int at_within_extent_returns_bad() {
  std::array<Holder, 3> a{};
  (void)a.at(2);
  int* null = nullptr;
  return *null;
}

// ---------------------------------------------------------------------------
// the pointer accessors stay unmodelled and havoc the array, so no element
// value survives them: as before, in both directions
// ---------------------------------------------------------------------------

int pointer_write_then_index_read_bad() {
  int value = 1;
  std::array<Holder, 3> a = {{{&value}, {&value}, {&value}}};
  a[2].p = &value;
  (a.begin() + 2)->p = nullptr;
  if (a[2].p == nullptr) {
    int* null = nullptr;
    return *null;
  }
  return 0;
}

int index_write_then_pointer_read_ok() {
  int value = 1;
  std::array<Holder, 3> a = {{{&value}, {&value}, {&value}}};
  (a.begin() + 2)->p = nullptr;
  a[2].p = &value;
  return *(a.begin() + 2)->p;
}

// ---------------------------------------------------------------------------
// arrays reached from the caller keep the unmodelled accessors: their elements
// stay values the call returns, so an unguarded dereference keeps being
// reported, and a guard on one access still does not reach the next
// ---------------------------------------------------------------------------

int caller_array_unguarded_bad(std::array<State, 4>& st) {
  return *st[0].async.front();
}

int caller_array_wrong_index_bad(std::array<State, 4>& st) {
  if (st[0].async.front()) {
    sink = *st[1].async.front();
  }
  return sink;
}

int FP_caller_array_guard_ok(std::array<State, 4>& st) {
  if (st[0].async.front()) {
    sink = *st[0].async.front();
  }
  return sink;
}

// elements of non-class type are left alone as well: code walks them as a
// buffer with pointer arithmetic, which reaches cells the model does not know
int FP_scalar_element_identity_ok(const std::array<int, 2>& in) {
  std::array<int, 2> a = in;
  if (a[0] == 0) {
    if (a[0] != 0) {
      int* q = nullptr;
      return *q;
    }
  }
  return 0;
}

// ---------------------------------------------------------------------------
// a copy modified through an element is modified: the accessors give the
// element's address inside the copy. Each _ok case was reported before.
// ---------------------------------------------------------------------------

struct Lanes {
  std::array<std::bitset<64>, 4> bits;
  std::string name;
};

void consume(const Lanes& lanes);

void copy_set_element_ok(const Lanes& w) {
  Lanes k = w;
  k.bits[0].set(3);
  consume(k);
}

void copy_assign_element_ok(const Lanes& w) {
  Lanes k = w;
  k.bits[1] = std::bitset<64>(1);
  consume(k);
}

void copy_at_set_ok(const Lanes& w) {
  Lanes k = w;
  k.bits.at(1).set(2);
  consume(k);
}

void copy_front_reset_ok(const Lanes& w) {
  Lanes k = w;
  k.bits.front().reset();
  consume(k);
}

void consume_names(const std::array<std::string, 2>& names);

void copy_of_array_modified_ok(const std::array<std::string, 2>& w) {
  std::array<std::string, 2> a = w;
  a[0].append("x");
  consume_names(a);
}

// the copy is only read through an accessor, so it is never modified
void copy_read_element_bad(const Lanes& w) {
  Lanes k = w;
  sink = static_cast<int>(k.bits[0].count());
  consume(k);
}

// an accessor called with nothing stored through it modifies nothing
void copy_accessor_only_bad(const Lanes& w) {
  Lanes k = w;
  (void)k.bits[2];
  consume(k);
}

// ---------------------------------------------------------------------------
// A zero-extent std::array has no element and is not matched at all: the
// libc++ of this suite keeps an aligned buffer of another element type in its
// place. Its iteration stays the unmodelled one.
// ---------------------------------------------------------------------------

int zero_extent_iteration_ok(std::array<State, 0>& z) {
  int n = 0;
  for (const State& s : z) {
    n += s.allowance ? 1 : 0;
  }
  return n;
}

// ---------------------------------------------------------------------------
// An element's address used as a cursor over the array: Pulse names p[k] apart
// from the k-th element, and a callee's writes through &a[0] do not reach a[1].
// A procedure that uses an element address as a value keeps the unmodelled
// accessors, so these behave as before: the fill is silent and the cursor
// write is reported. The C-array twins show the gap the model would otherwise
// bring to std::array.
// ---------------------------------------------------------------------------

void init_holders(Holder* h);

int element_address_filled_ok() {
  std::array<Holder, 2> a{};
  init_holders(&a[0]);
  return *a[1].p;
}

int FP_carray_element_address_filled_ok() {
  Holder a[2] = {};
  init_holders(&a[0]);
  return *a[1].p;
}

int element_cursor_write_bad() {
  int value = 1;
  std::array<Holder, 2> a = {{{&value}, {&value}}};
  Holder* h = &a[0];
  h[1].p = nullptr;
  if (a[1].p == nullptr) {
    int* null = nullptr;
    return *null;
  }
  return 0;
}

int FN_carray_element_cursor_write_bad() {
  int value = 1;
  Holder a[2] = {{&value}, {&value}};
  Holder* h = &a[0];
  h[1].p = nullptr;
  if (a[1].p == nullptr) {
    int* null = nullptr;
    return *null;
  }
  return 0;
}

int manifest_null_bad() {
  const int* p = nullptr;
  return *p;
}

} // namespace std_array_element_identity
