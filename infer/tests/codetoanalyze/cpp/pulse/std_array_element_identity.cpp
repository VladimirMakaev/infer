/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <array>

// Two accesses of the same std::array index must name the same cell, exactly as
// they do for a C array member. Before the std::array model each accessor was an
// unknown call returning a fresh value, so every path fact proved about an
// element was lost at the next access.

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

int sink;

// ---------------------------------------------------------------------------
// element identity, with no pointer involved at all: the inner branch is
// infeasible, so reaching the dereference means the two reads disagreed.
// ---------------------------------------------------------------------------

int field_identity_ok(std::array<State, 4>& st) {
  if (st[0].allowance) {
    if (!st[0].allowance) {
      int* q = nullptr;
      return *q;
    }
  }
  return 0;
}

int field_identity_carray_ok(State st[4]) {
  if (st[0].allowance) {
    if (!st[0].allowance) {
      int* q = nullptr;
      return *q;
    }
  }
  return 0;
}

// ---------------------------------------------------------------------------
// a null guard established through one subscript must survive the next one
// ---------------------------------------------------------------------------

int stdarray_const_guard_ok(std::array<State, 4>& st) {
  if (st[0].async.front()) {
    sink = *st[0].async.front();
  }
  return sink;
}

int stdarray_loop_guard_ok(std::array<State, 4>& st) {
  for (unsigned r = 0; r < 4; r++) {
    if (st[r].async.front()) {
      sink = *st[r].async.front();
    }
  }
  return sink;
}

int two_subscripts_ok(std::array<State, 4>& st) {
  const int* a = st[0].async.front();
  if (a) {
    sink = *st[0].async.front();
  }
  return sink;
}

int via_at_ok(std::array<State, 4>& st) {
  if (st.at(0).async.front()) {
    sink = *st.at(0).async.front();
  }
  return sink;
}

int via_data_ok(std::array<State, 4>& st) {
  if (st.data()[0].async.front()) {
    sink = *st.data()[0].async.front();
  }
  return sink;
}

int via_front_ok(std::array<State, 4>& st) {
  if (st.front().async.front()) {
    sink = *st.front().async.front();
  }
  return sink;
}

int via_back_ok(std::array<State, 4>& st) {
  if (st.back().async.front()) {
    sink = *st.back().async.front();
  }
  return sink;
}

// ---------------------------------------------------------------------------
// controls that were already correct and must stay silent
// ---------------------------------------------------------------------------

int carray_const_ok(State st[4]) {
  if (st[0].async.front()) {
    sink = *st[0].async.front();
  }
  return sink;
}

int carray_loop_ok(State st[4]) {
  for (unsigned r = 0; r < 4; r++) {
    if (st[r].async.front()) {
      sink = *st[r].async.front();
    }
  }
  return sink;
}

int retained_pointer_ok(std::array<State, 4>& st) {
  for (unsigned r = 0; r < 4; r++) {
    const int* p = st[r].async.front();
    if (p) {
      sink = *p;
    }
  }
  return sink;
}

int one_subscript_ref_ok(std::array<State, 4>& st) {
  State& s = st[0];
  if (s.async.front()) {
    sink = *s.async.front();
  }
  return sink;
}

// scalar baselines: no array anywhere, correct before and after
int scalar_two_calls_ok(State& s) {
  if (s.async.front()) {
    sink = *s.async.front();
  }
  return sink;
}

int scalar_two_calls_and_ok(State& s) {
  if (s.async.front() && s.allowance) {
    sink = *s.async.front();
  }
  return sink;
}

int scalar_retained_ok(State& s) {
  const int* p = s.async.front();
  if (p) {
    sink = *p;
  }
  return sink;
}

int scalar_bool_cache_ok(State& s) {
  bool pop = s.async.front();
  if (pop) {
    sink = *s.async.front();
  }
  return sink;
}

int scalar_bool_cache_and_ok(State& s) {
  bool pop = s.async.front() && s.allowance;
  if (pop) {
    sink = *s.async.front();
  }
  return sink;
}

// ---------------------------------------------------------------------------
// true positives: must keep reporting. An unguarded dereference is still
// unguarded once the elements are addressed precisely.
// ---------------------------------------------------------------------------

int stdarray_unguarded_bad(std::array<State, 4>& st) {
  return *st[0].async.front();
}

int stdarray_loop_unguarded_bad(std::array<State, 4>& st) {
  for (unsigned r = 0; r < 4; r++) {
    sink = *st[r].async.front();
  }
  return sink;
}

int carray_unguarded_bad(State st[4]) { return *st[0].async.front(); }

int carray_loop_unguarded_bad(State st[4]) {
  for (unsigned r = 0; r < 4; r++) {
    sink = *st[r].async.front();
  }
  return sink;
}

int scalar_unguarded_bad(State& s) { return *s.async.front(); }

int manifest_null_bad() {
  const int* p = nullptr;
  return *p;
}

// A guard on one index says nothing about a different index.
int wrong_index_guard_bad(std::array<State, 4>& st) {
  if (st[0].async.front()) {
    sink = *st[1].async.front();
  }
  return sink;
}

// ---------------------------------------------------------------------------
// by-type member lookup. This suite builds against libc++, whose inline member
// is `__elems_`; libstdc++ names it `_M_elems`. The model finds the single
// field of array type, so both are covered -- a name match would have modelled
// one standard library and silently done nothing for the other, and this case
// is what makes that failure visible rather than silent.
// ---------------------------------------------------------------------------

int by_type_member_lookup_ok(std::array<State, 4>& st) {
  State& viaSubscript = st[0];
  const State* viaData = st.data();
  if (viaSubscript.async.front()) {
    // same cell reached through two different accessors
    sink = *viaData[0].async.front();
  }
  return sink;
}

// ---------------------------------------------------------------------------
// CROSS-ACCESSOR agreement, one case per pair this model claims to unify.
// A suite of `via_X_ok` cases cannot test this: giving every accessor its own
// stable cell keeps each of those silent, because they use one accessor on both
// sides. Only a case that GUARDS through one accessor and DEREFERENCES through
// another can see the disagreement, which is exactly how the pointer accessors
// were found addressing one level below the reference accessors.
// ---------------------------------------------------------------------------

int cross_subscript_at_ok(std::array<State, 4>& st) {
  if (st[0].async.front()) {
    sink = *st.at(0).async.front();
  }
  return sink;
}

int cross_subscript_data_ok(std::array<State, 4>& st) {
  if (st[0].async.front()) {
    sink = *st.data()[0].async.front();
  }
  return sink;
}

int cross_subscript_front_ok(std::array<State, 4>& st) {
  if (st[0].async.front()) {
    sink = *st.front().async.front();
  }
  return sink;
}

int cross_data_at_ok(std::array<State, 4>& st) {
  if (st.data()[0].async.front()) {
    sink = *st.at(0).async.front();
  }
  return sink;
}

// The C-array twin of the cross-accessor shape: already correct before this
// model, and the control showing the property is the ordinary C-array one
// rather than something std::array-specific.
int cross_carray_ok(State st[4]) {
  State* p = st;
  if (st[0].async.front()) {
    sink = *p[0].async.front();
  }
  return sink;
}

// A guard on index 0 still says nothing about index 1, whichever accessors are
// mixed: the pair must agree on the CELL, not collapse the index.
int cross_accessor_wrong_index_bad(std::array<State, 4>& st) {
  if (st[0].async.front()) {
    sink = *st.data()[1].async.front();
  }
  return sink;
}

// ---------------------------------------------------------------------------
// KNOWN LIMITATION, recorded with the behaviour it actually has rather than
// fixed here. A fact proved through st[k] does not survive a use through
// *(st.begin() + k): Pulse keeps ArrayAccess and Dereference as distinct
// accesses and normalises neither into the other, so pointer arithmetic
// followed by a dereference never meets subscripting. The subscript forms DO
// meet each other -- st[k], st.at(k), st.data()[k] and st.begin()[k] are one
// cell, which is what this model delivers.
//
// The plain C-array twin below reports identically, with no std::array
// anywhere. That is what shows the gap belongs to Pulse's C-array handling and
// is not introduced by this model; without the twin this case would read as a
// regression caused by the change. Measured on both shapes before this commit.
// ---------------------------------------------------------------------------

int FP_iterator_arithmetic_identity_ok(std::array<State, 4>& st) {
  if (st[1].async.front()) {
    sink = *(*(st.begin() + 1)).async.front();
  }
  return sink;
}

int FP_carray_pointer_arithmetic_identity_ok(State (&arr)[4]) {
  if (arr[1].async.front()) {
    sink = *(*(arr + 1)).async.front();
  }
  return sink;
}

// ---------------------------------------------------------------------------
// at() bounds behaviour is unchanged by this model: at() is addressed exactly
// as operator[] is, as it already is for std::vector. Pulse did not report an
// out-of-range at() before and does not now; pinned so a future bounds change
// is a deliberate expectation move rather than a silent one.
// ---------------------------------------------------------------------------

int FN_at_out_of_range_bad(std::array<State, 4>& st) {
  return st.at(7).allowance ? 1 : 0;
}

} // namespace std_array_element_identity
