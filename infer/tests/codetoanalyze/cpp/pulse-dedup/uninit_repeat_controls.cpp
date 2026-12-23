/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <optional>

// Reads of unwritten values that look repeated but are not, or not on every path: every report
// below is kept, except where a comment says otherwise.
namespace uninit_repeat_controls {

struct Cell {
  float x, y;
};

float read_value(const Cell& cell) { return cell.x; }

float read_pointer(float* p) { return *p; }

void throw_value() { throw 1; }

void leave_unwritten(Cell* p) {
  Cell next;
  *p = next;
}

// two rows: the copy is of another object, written by the same text in the same macro
#define READ_COPIES                \
  {                                \
    Cell source;                   \
    Cell first = source;           \
    value = read_value(first);     \
  }                                \
  {                                \
    Cell source;                   \
    Cell second = source;          \
    value += read_value(second);   \
  }

float macro_collision_bad() {
  float value;
  READ_COPIES
  return value;
}

// two rows: the copy is of a or of b, depending on the path, and each call reads it on one path
float conditional_origins_bad(bool first) {
  Cell a, b;
  Cell good{0.f, 0.f};
  Cell* p = first ? &a : &b;
  Cell copy = *p;
  float result = read_value(first ? copy : good);
  return result + read_value(first ? good : copy);
}

// one row: both calls read the one copy of a and the first dominates, though on another path
float conditional_witness_bad(bool first) {
  Cell a;
  Cell copy = a;
  Cell good{0.f, 0.f};
  float result = read_value(first ? copy : good);
  return result + read_value(first ? good : copy);
}

// two rows: the throw skips the first read, which no edge of the procedure shows
float exception_bypasses_witness_bad(bool raise) {
  Cell source;
  Cell copy = source;
  float value = 0.f;
  try {
    if (raise) {
      throw_value();
    }
    value = read_value(copy);
  } catch (...) {
  }
  return value + read_value(copy);
}

// two rows: value() throws on an empty optional, which skips the first read
float optional_bypasses_witness_bad(bool empty) {
  Cell source;
  Cell copy = source;
  std::optional<int> opt;
  if (!empty) {
    opt.emplace(7);
  }
  float value = 0.f;
  try {
    (void)opt.value();
    value = read_value(copy);
  } catch (...) {
    value = 1.f;
  }
  return value + read_value(copy);
}

template <typename T>
float read_twice_in_template(T) {
  Cell cell;
  float r = read_value(cell);
  return r + read_value(cell);
}

// two rows: the reports of the two instances are merged, and a report merged from another
// procedure keeps its entry
float template_instances_bad() {
  return read_twice_in_template(1) + read_twice_in_template(1.f);
}

// the value read in the loop has a name, given by its declaration, which must not make the
// states of the loop differ from those of the turn before and crowd out the others: the null
// dereference after the loop, on one of the sixteen paths into it, is reported too
void loop_reads_value_then_null_bad(bool a, bool b, bool c, bool d, int n) {
  Cell cell;
  int x = 0;
  if (a) {
    x += 1;
  }
  if (b) {
    x += 2;
  }
  if (c) {
    x += 4;
  }
  if (d) {
    x += 8;
  }
  for (int i = 0; i < n; i++) {
    read_value(cell);
  }
  int* p = nullptr;
  if (x == 15) {
    *p = 1;
  }
}

// two rows: the copies are of two objects, at one printed line and column
float location_collision_bad() {
  float result;
  {
    Cell source;
#line 100
    Cell copied = source;
#line 115
    result = read_value(copied);
  }
  {
    Cell source;
#line 100
    Cell copied = source;
#line 122
    return result + read_value(copied);
  }
}

// two rows: the callee gives the source a new unwritten value before the second copy, at the same
// printed line and column as the first
float rewritten_at_same_location_bad() {
  Cell source;
#line 200
  Cell saved = source;
#line 215
  float value = read_value(saved);
  leave_unwritten(&source);
#line 200
  Cell fresh = source;
#line 225
  return value + read_value(fresh);
}

// two rows: the reads at line 300 are one entry; the one in the first branch repeats the read
// before it, the one in the other branch is the only report on its path
float merged_across_nodes_then_bad(bool g) {
  Cell source;
  Cell copy = source;
  float v = 0.f;
  if (g) {
    v += read_value(copy);
#line 300
    v += read_value(copy);
  } else {
#line 300
    v += read_value(copy);
  }
  return v;
}

// two rows: as above, with the branches the other way round
float merged_across_nodes_else_bad(bool g) {
  Cell source;
  Cell copy = source;
  float v = 0.f;
  if (g) {
#line 400
    v += read_value(copy);
  } else {
    v += read_value(copy);
#line 400
    v += read_value(copy);
  }
  return v;
}

// two rows: the turns of the loop give the copy the unwritten value of another object, which the
// read after the loop shows too, so that read is kept although the read before the loop showed the
// first value
float loop_rewrites_copy_bad(int n) {
  Cell source;
  Cell copy = source;
  float v = read_value(copy);
  for (int i = 0; i < n; i++) {
    Cell other;
    copy = other;
  }
  return v + read_value(copy);
}

bool keep_going();

// one row, should be two: a turn of the loop gives the copy the unwritten value of other, but Pulse
// lets only the state that never entered the loop leave it (the states of the turns hold the result
// of keep_going() as true, so the exit is unreachable from them, without this change too), so the
// read after the loop is reached only with the first value, which the read before the loop shows
float FN_unknown_condition_loop_rewrites_copy_bad() {
  Cell source;
  Cell copy = source;
  float v = read_value(copy);
  while (keep_going()) {
    Cell other;
    copy = other;
  }
  return v + read_value(copy);
}

} // namespace uninit_repeat_controls
