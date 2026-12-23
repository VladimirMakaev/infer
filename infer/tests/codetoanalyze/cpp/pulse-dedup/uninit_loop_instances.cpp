/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// An instruction on a loop can create a new unwritten value, or read or copy a different one, on
// each turn: two distinct values met there must not get one name. Each procedure below reports
// both values, except where a comment says otherwise.
namespace uninit_loop_instances {

struct Cell {
  float x, y;
};

float read_value(const Cell& cell) { return cell.x; }

void init_bug_A(Cell* p) {
  Cell tmp;
  *p = tmp;
}

void init_bug_B(Cell* p) {
  Cell tmp;
  *p = tmp;
}

void leave_unwritten(Cell* p) {
  Cell next;
  *p = next;
}

// two rows: the read in the loop shows the value of init_bug_A, then on the next turn the value of
// init_bug_B, which only the read after the loop shows
float loop_two_callees_same_read_bad() {
  Cell source;
  init_bug_A(&source);
  float sum = 0.f;
  int i = 0;
  do {
    sum += read_value(source);
    if (i == 0) {
      init_bug_B(&source);
    }
    ++i;
  } while (i < 2);
  return sum + read_value(source);
}

// two rows: the same with a loop made by a goto
float goto_loop_two_callees_bad() {
  Cell source;
  init_bug_A(&source);
  float sum = 0.f;
  int i = 0;
again:
  sum += read_value(source);
  if (i == 0) {
    init_bug_B(&source);
    ++i;
    goto again;
  }
  return sum + read_value(source);
}

// two rows: the copy in the loop copies the unwritten value of source, then on the next turn the one
// leave_unwritten gives it
float loop_same_instr_copy_new_value_bad() {
  Cell source;
  Cell c;
  float sum = 0.f;
  int i = 0;
  do {
    c = source;
    sum += read_value(c);
    if (i == 0) {
      leave_unwritten(&source);
    }
    ++i;
  } while (i < 2);
  return sum + read_value(c);
}

// two rows: the copy through the pointer gives c the value of a on the first turn and of b on the
// next, two values with different names
float ptr_reassigned_same_copy_in_loop_bad() {
  Cell a, b;
  Cell* p = &a;
  Cell c;
  float sum = 0.f;
  int i = 0;
  do {
    c = *p;
    sum += read_value(c);
    p = &b;
    ++i;
  } while (i < 2);
  return sum + read_value(c);
}

// one row: the value is named by its declaration, which runs once, and the read after the loop,
// which does not write it, repeats the read before the loop
float named_before_loop_bad(int n) {
  Cell source;
  float sum = read_value(source);
  for (int i = 0; i < n; i++) {
    sum += 1.f;
  }
  return sum + read_value(source);
}

} // namespace uninit_loop_instances
