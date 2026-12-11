/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// An unwritten value is reported at its first use only, whether the use is a direct read or a call
// that reads it, and whether the callee gets the value itself or a copy of it.

namespace uninit_once_per_origin {

struct Pair {
  float x;
  float y;
};

struct Quad {
  Pair a;
  Pair b;
};

float read_x(Pair p) { return p.x; }

float read_x_plus_one(Pair p) { return p.x + 1.f; }

float read_y(Pair p) { return p.y; }

float read_x_ref(const Pair& p) { return p.x; }

float read_y_ref(const Pair& p) { return p.y; }

float read_xy(Pair p) { return p.x + p.y; }

float read_xy_ref(const Pair& p) { return p.x + p.y; }

bool equal_x(const Pair& p, const Pair& q) {
  if (p.x == q.x) {
    return true;
  }
  return false;
}

bool equal_x_by_value(Pair p, Pair q) {
  if (p.x == q.x) {
    return true;
  }
  return false;
}

float read_x_of_both(Pair p, Pair q) { return p.x + q.x; }

int read_int(int i) { return i; }

Pair min_pair(Pair p, Pair r) {
  Pair t;
  t.x = p.x < r.x ? p.x : r.x;
  t.y = p.y < r.y ? p.y : r.y;
  return t;
}

Pair max_pair(Pair p, Pair r) {
  Pair t;
  t.x = p.x > r.x ? p.x : r.x;
  t.y = p.y > r.y ? p.y : r.y;
  return t;
}

// leaves the result unwritten when [k] is not 0
Quad make_quad(int k) {
  Quad q;
  if (k == 0) {
    q.a = {0.f, 0.f};
    q.b = {1.f, 1.f};
  }
  return q;
}

// each copy passed by value used to be reported again
float passed_by_value_twice_bad() {
  Pair u;
  float r = read_x(u);
  return r + read_x(u);
}

float passed_by_ref_twice_bad() {
  Pair u;
  float r = read_x_ref(u);
  return r + read_x_ref(u);
}

float by_ref_then_by_value_bad() {
  Pair u;
  float r = read_x_ref(u);
  return r + read_x(u);
}

float two_callees_by_value_bad() {
  Pair u;
  float r = read_x(u);
  return r + read_x_plus_one(u);
}

// reading the copy reports, reading the source after it used to report again
float copy_then_source_read_bad() {
  Pair u;
  Pair t = u;
  float r = t.x;
  return r + u.x;
}

// the first call reports [u.x], which the second one reads again
float both_fields_then_first_bad() {
  Pair u;
  float r = read_xy(u);
  return r + read_x(u);
}

float both_fields_then_first_by_ref_bad() {
  Pair u;
  float r = read_xy_ref(u);
  return r + read_x_ref(u);
}

// distinct unwritten values are each reported once

// the first call reads [u.y] too but reports only [u.x]
float second_field_later_bad() {
  Pair u;
  float r = read_xy(u);
  return r + read_y(u);
}

float second_field_later_by_ref_bad() {
  Pair u;
  float r = read_xy_ref(u);
  return r + read_y_ref(u);
}

// [u.x] and [v.x] may be proven equal, they are still two unwritten values
float equal_unwritten_values_bad() {
  Pair u;
  Pair v;
  if (equal_x(u, v)) {
    return read_x(v);
  }
  return 0.f;
}

float equal_unwritten_values_by_value_bad() {
  Pair u;
  Pair v;
  if (equal_x_by_value(u, v)) {
    return read_x(v);
  }
  return 0.f;
}

// [min_pair] reports the [x] of each member, [max_pair] the [y], which [min_pair] read too
void min_then_max_bad(int k, Pair* out) {
  Quad q = make_quad(k);
  Pair lo = {1e30f, 1e30f};
  Pair hi = {-1e30f, -1e30f};
  lo = min_pair(lo, q.a);
  lo = min_pair(lo, q.b);
  hi = max_pair(hi, q.a);
  hi = max_pair(hi, q.b);
  out[0] = lo;
  out[1] = hi;
}

float distinct_locals_by_value_bad() {
  Pair u;
  Pair v;
  float r = read_x(u);
  return r + read_x(v);
}

void distinct_objects_min_then_max_bad(int k, Pair* out) {
  Quad q1 = make_quad(k);
  Quad q2 = make_quad(k);
  Pair lo = {1e30f, 1e30f};
  Pair hi = {-1e30f, -1e30f};
  lo = min_pair(lo, q1.a);
  lo = min_pair(lo, q1.b);
  hi = max_pair(hi, q2.a);
  hi = max_pair(hi, q2.b);
  out[0] = lo;
  out[1] = hi;
}

// the first call does not read [u.y]
float other_field_later_bad() {
  Pair u;
  float r = read_x(u);
  return r + read_y(u);
}

// the first call reports [u] only, [v] is reported at its next use
float two_arguments_then_second_bad() {
  Pair u;
  Pair v;
  float r = read_x_of_both(u, v);
  return r + read_x(v);
}

float written_between_calls_bad() {
  Pair u;
  float r = read_x(u);
  u.x = 1.f;
  u.y = 2.f;
  return r + read_x(u);
}

int scalar_read_twice_bad() {
  int i;
  int r = read_int(i);
  return r + read_int(i);
}

float written_twice_ok() {
  Pair u;
  u.x = 1.f;
  u.y = 2.f;
  float r = read_x(u);
  return r + read_x(u);
}

void written_min_then_max_ok(Pair* out) {
  Quad q = make_quad(0);
  Pair lo = {1e30f, 1e30f};
  Pair hi = {-1e30f, -1e30f};
  lo = min_pair(lo, q.a);
  hi = max_pair(hi, q.a);
  out[0] = lo;
  out[1] = hi;
}

float read_x_through_helper(const Pair& v) { return read_x(v); }

// FN: the helper's copy of [v] is not a use, and its callee's read of the copy is not required of
// [v] either, so the callers do not learn that [v.x] must be initialized
float FN_through_helper_bad() {
  Pair u;
  return read_x_through_helper(u);
}

float FN_two_through_helper_bad() {
  Pair u;
  Pair w;
  float r = read_x_through_helper(u);
  return r + read_x_through_helper(w);
}

float through_helper_ok() {
  Pair u = {1.f, 2.f};
  return read_x_through_helper(u);
}

} // namespace uninit_once_per_origin
