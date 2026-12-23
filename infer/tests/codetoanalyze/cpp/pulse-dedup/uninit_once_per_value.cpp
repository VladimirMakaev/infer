/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// An unwritten value is reported once in a procedure: a later read of the same value is not
// reported again when every path to it passes a report of that value. Different values, and
// reads that do not follow a report on every path, keep their reports. The same file in
// cpp/pulse, which runs with filtering off, keeps every report.
namespace uninit_once_per_value {

struct Pair {
  float x, y;
};

float read_x(Pair p) { return p.x; }

float read_y(Pair p) { return p.y; }

float read_x_ref(const Pair& p) { return p.x; }

float read_one(Pair p, bool pick_x) {
  if (pick_x) {
    return p.x;
  }
  return p.y;
}

Pair min_pair(Pair l, Pair r) {
  Pair t;
  t.x = l.x < r.x ? l.x : r.x;
  t.y = l.y < r.y ? l.y : r.y;
  return t;
}

Pair max_pair(Pair l, Pair r) {
  Pair t;
  t.x = l.x > r.x ? l.x : r.x;
  t.y = l.y > r.y ? l.y : r.y;
  return t;
}

struct Box {
  Pair a;
  Pair b;
};

// one row: the second copy holds the value the first one reported
float passed_by_value_twice_bad() {
  Pair p;
  float r = read_x(p);
  return r + read_x(p);
}

// one row: the second call reads the cell the first one reported
float passed_by_ref_twice_bad() {
  Pair p;
  float r = read_x_ref(p);
  return r + read_x_ref(p);
}

// one row
float by_ref_then_by_value_bad() {
  Pair p;
  float r = read_x_ref(p);
  return r + read_x(p);
}

// one row: the copy and its source hold one value
float copy_then_source_bad() {
  Pair p;
  Pair copy = p;
  float r = copy.x;
  return r + p.x;
}

// two rows, at the min calls: each max call reads a value a min call reported
void min_then_max_bad(Pair* out) {
  Box box;
  Pair lo = {1e30f, 1e30f};
  Pair hi = {-1e30f, -1e30f};
  lo = min_pair(lo, box.a);
  lo = min_pair(lo, box.b);
  hi = max_pair(hi, box.a);
  hi = max_pair(hi, box.b);
  out[0] = lo;
  out[1] = hi;
}

Box make_box(bool write) {
  Box b;
  if (write) {
    b.a.x = 0.f;
    b.a.y = 0.f;
    b.b.x = 1.f;
    b.b.y = 1.f;
  }
  return b;
}

// two rows: a value a callee left unwritten has no name, so its second read is reported too
void callee_left_read_twice_bad(bool write, Pair* out) {
  Box box = make_box(write);
  Pair lo = {1e30f, 1e30f};
  Pair hi = {-1e30f, -1e30f};
  lo = min_pair(lo, box.a);
  hi = max_pair(hi, box.a);
  out[0] = lo;
  out[1] = hi;
}

// two rows: the call reports one field on each path, and only one of them is shown there; the
// other field keeps the row of its own later read
float two_values_one_call_bad(bool pick_x) {
  Pair p;
  float first = read_one(p, pick_x);
  if (pick_x) {
    return first + read_x(p);
  }
  return first + read_y(p);
}

// two rows: the first report is suppressed, so it shows nothing and the next read keeps its row;
// the read after that repeats the one shown
float suppressed_first_read_bad() {
  Pair p;
  float r = read_x_ref(p); // @infer-ignore PULSE_UNINITIALIZED_VALUE

  r = r + read_x_ref(p);
  return r + read_x_ref(p);
}

// two rows: different fields are different values
float other_field_later_bad() {
  Pair p;
  float r = read_x(p);
  return r + read_y(p);
}

// two rows: different objects
float distinct_objects_bad() {
  Pair p;
  Pair q;
  float r = read_x(p);
  return r + read_x(q);
}

// two rows: neither read follows the other
float copied_before_branches_bad(bool c) {
  Pair p;
  Pair copy = p;
  if (c) {
    return copy.x;
  }
  return copy.x + 1.f;
}

// two rows: the assignment gives p the value of q, not the one saved had copied
float reassigned_from_other_bad() {
  Pair p;
  Pair q;
  Pair saved = p;
  p = q;
  float r = read_x(p);
  return r + read_x(saved);
}

void leave_unwritten(Pair* p) {
  Pair t;
  *p = t;
}

// two rows: the callee leaves a new unwritten value in the reported cell
float unwritten_again_by_callee_bad() {
  Pair p;
  float r = read_x_ref(p);
  leave_unwritten(&p);
  return r + read_x_ref(p);
}

// one row: the second call reads a written value
float written_between_calls_bad() {
  Pair p;
  float r = read_x(p);
  p.x = 1.f;
  p.y = 2.f;
  return r + read_x(p);
}

float written_ok() {
  Pair p = {1.f, 2.f};
  float r = read_x(p);
  return r + read_x(p);
}

} // namespace uninit_once_per_value
