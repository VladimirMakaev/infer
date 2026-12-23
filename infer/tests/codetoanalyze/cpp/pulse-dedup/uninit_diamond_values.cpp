/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Different unwritten values can reach one cell from the two branches of a condition: the values two
// callees leave there, or the value of the declaration on one branch and a callee's on the other.
// No copy or read after the join may give them one name. Each procedure below reports both values,
// except where a comment says otherwise.
namespace uninit_diamond_values {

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

// two rows: c holds the value of init_bug_A on one branch and of init_bug_B on the other, the copy
// after the join must not name them, and only the second read shows the value of init_bug_B
float diamond_copy_then_branch_read_c_bad(bool first) {
  Cell c;
  if (first) {
    init_bug_A(&c);
  } else {
    init_bug_B(&c);
  }
  Cell copy = c;
  Cell good{0.f, 0.f};
  float result = read_value(first ? c : good);
  return result + read_value(first ? good : c);
}

// two rows: the read at the join shows the value of init_bug_A, the read in the branch after it
// only the value of init_bug_B
float diamond_read_two_callees_bad(bool cond) {
  Cell c;
  if (cond) {
    init_bug_A(&c);
  } else {
    init_bug_B(&c);
  }
  float r = read_value(c);
  if (!cond) {
    r += read_value(c);
  }
  return r;
}

// two rows: the copy holds the declared value of c on one branch and the value of init_bug_B on the
// other
float diamond_copy_local_vs_callee_bad(bool first) {
  Cell c;
  if (!first) {
    init_bug_B(&c);
  }
  Cell copy = c;
  Cell good{0.f, 0.f};
  float result = read_value(first ? copy : good);
  return result + read_value(first ? good : copy);
}

// two rows: the copy holds the value of init_bug_A on one branch and of init_bug_B on the other
float diamond_copy_two_callees_bad(bool first) {
  Cell c;
  if (first) {
    init_bug_A(&c);
  } else {
    init_bug_B(&c);
  }
  Cell copy = c;
  Cell good{0.f, 0.f};
  float result = read_value(first ? copy : good);
  return result + read_value(first ? good : copy);
}

// two rows: c is a copy of the declared value of a on one branch and of b on the other
float diamond_two_locals_copy_bad(bool first) {
  Cell a, b, c;
  if (first) {
    c = a;
  } else {
    c = b;
  }
  Cell copy = c;
  Cell good{0.f, 0.f};
  float result = read_value(first ? copy : good);
  return result + read_value(first ? good : copy);
}

// one row: both branches leave the declared value of c unwritten, so the read in the branch after
// the join shows the same value as the read at the join, through a copy made before the branches
float diamond_same_declared_value_bad(bool cond) {
  Cell c;
  Cell copy = c;
  float r = cond ? 1.f : 2.f;
  r += read_value(c);
  if (!cond) {
    r += read_value(copy);
  }
  return r;
}

} // namespace uninit_diamond_values
