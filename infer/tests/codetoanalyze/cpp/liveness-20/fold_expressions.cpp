/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace fold_expressions {

bool consume(int, int&);
void use(int);

// each element of the fold is instantiated from the same pattern: every
// increment but the last selects the next cell, so the increment is live
template <class... V>
bool counter_fold_ok(const int* cells, V&... values) {
  unsigned i = 0;
  return (consume(cells[i++], values) && ...);
}

bool call_counter_fold(const int* cells, int& a, int& b, int& c) {
  return counter_fold_ok(cells, a, b, c);
}

template <class... V>
void counter_comma_fold_ok(const int* cells, V&... values) {
  unsigned i = 0;
  (consume(cells[i++], values), ...);
}

void call_counter_comma_fold(const int* cells, int& a, int& b) {
  counter_comma_fold_ok(cells, a, b);
}

// instantiated with one element only: the increment is never read
template <class... V>
bool counter_fold_one_element_bad(const int* cells, V&... values) {
  unsigned i = 0;
  return (consume(cells[i++], values) && ...);
}

bool call_counter_fold_one_element(const int* cells, int& a) {
  return counter_fold_one_element_bad(cells, a);
}

// no element reads the write in the pattern
template <class... V>
void unread_write_in_fold_bad(V... values) {
  int last = 0;
  ((last = values), ...);
}

void call_unread_write_in_fold(int a, int b) { unread_write_in_fold_bad(a, b); }

template <class... V>
int sum_fold_ok(V... values) {
  int sum = 0;
  ((sum += values), ...);
  return sum;
}

int call_sum_fold(int a, int b) { return sum_fold_ok(a, b); }

// two increments on one line are two different writes
// clang-format off
void two_increments_on_one_line_bad(const int* cells, int& a) {
  unsigned i = 0;
  consume(cells[i++], a); i++;
}
// clang-format on

// two writes in one macro body share the location of the expansion
#define RESET_THEN_SET(x, v) \
  x = 42;                    \
  x = (v)

int macro_body_writes_bad(int v) {
  int x;
  RESET_THEN_SET(x, v);
  return x;
}

#define TWICE(stmt) \
  stmt;             \
  stmt

int macro_argument_writes_bad(int v) {
  int x;
  TWICE(x = v);
  return x;
}

void dead_store_bad(int n) { n = 42; }

void live_store_ok(int n) {
  n = 42;
  use(n);
}

} // namespace fold_expressions
