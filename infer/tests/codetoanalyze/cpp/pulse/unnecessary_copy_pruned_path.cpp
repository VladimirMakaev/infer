/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <string>

struct SessionID {
  const std::string& getBeginString() const { return m_beginString; }
  std::string m_beginString;
};

const SessionID& get_session();
void sink(const std::string&);
[[noreturn]] void always_throws();
int scale(unsigned int);

// The copy is read and never modified, and the end of its scope is reachable
// only on a path the analyser proves infeasible. Nothing is abandoned here, so
// the copy is unnecessary on every path that was explored.
int copy_scope_end_infeasible_bad(int n) {
  if (n > 0) {
    std::string copied = get_session().getBeginString();
    sink(copied);
    if (n < 0) {
      return copied.size();
    }
    always_throws();
  }
  return 0;
}

// Same, with the infeasibility coming from an equality rather than a range.
int copy_scope_end_eq_infeasible_bad(int n) {
  if (n == 1) {
    std::string copied = get_session().getBeginString();
    sink(copied);
    if (n == 2) {
      return copied.size();
    }
    always_throws();
  }
  return 0;
}

// Part of the copy's scope is unreachable because the control flow cannot get
// there, not because the analysis gave up on it. Dead code is not a gap in what
// we know -- the assignment below cannot run on any execution -- so the copy is
// still unnecessary and still reports.
int copy_with_dead_code_in_scope_bad(int n) {
  std::string copied = get_session().getBeginString();
  sink(copied);
  if (n > 0) {
    return copied.size();
  }
  return 0;
  copied = "no execution reaches this"; // dead: no predecessor in the CFG
}

// The same shape, but with enough branching before the copy to exceed the
// disjunct limit. Here states really are abandoned, so one of them may have
// modified the copy without us seeing it: stay silent.
int copy_scope_end_with_dropped_disjuncts_ok(
    int n, int a, int b, int c, int d, int e, int f) {
  int acc = 0;
  if (a) {
    acc += 1;
  }
  if (b) {
    acc += 2;
  }
  if (c) {
    acc += 4;
  }
  if (d) {
    acc += 8;
  }
  if (e) {
    acc += 16;
  }
  if (f) {
    acc += 32;
  }
  if (n > 0) {
    std::string copied = get_session().getBeginString();
    sink(copied);
    if (n < 0) {
      return copied.size() + acc;
    }
    always_throws();
  }
  return acc;
}

// The shape of the production false positive this guard exists for: two loops
// over the same unsigned bound, with the copy between them. Leaving the first
// loop without iterating forces the bound to zero, which makes the second loop
// -- the code that overwrites the copy -- unreachable on exactly the paths that
// survive, while the paths that do iterate are abandoned above. The copy's
// scope end is reached on the surviving path, so the scope-end gate stays
// quiet; what says to say nothing is the unexplored region inside the scope.
int copy_overwritten_in_unexplored_loop_ok(
    unsigned int iterations, int a, int b, int c, int d, int e, int f) {
  int acc = 0;
  if (a) {
    acc += 1;
  }
  if (b) {
    acc += 2;
  }
  if (c) {
    acc += 4;
  }
  if (d) {
    acc += 8;
  }
  if (e) {
    acc += 16;
  }
  if (f) {
    acc += 32;
  }
  for (unsigned int i = 0; i < iterations; i++) {
    acc += scale(i);
  }
  std::string copied = get_session().getBeginString();
  sink(copied);
  for (unsigned int j = 0; j < iterations; j++) {
    copied = get_session().getBeginString();
  }
  return copied.size() + acc;
}

// The analysis unrolls a loop only a few times and then stops without having
// converged. The copy is overwritten on the sixth iteration, which it never
// reached: nothing was refuted there, so stay silent.
int copy_written_on_late_iteration_ok(int n) {
  std::string copied = get_session().getBeginString();
  for (int j = 0; j < n; j++) {
    if (j == 5) {
      copied = get_session().getBeginString();
    }
  }
  return copied.size();
}

// The same loop only reads the copy on that iteration. Code that only reads
// the copy cannot be hiding a modification of it, so it is still reported.
int copy_read_on_late_iteration_bad(int n) {
  std::string copied = get_session().getBeginString();
  int acc = 0;
  for (int j = 0; j < n; j++) {
    if (j == 5) {
      acc += copied.size();
    }
  }
  return acc;
}

size_t size_through_mutable_ref(std::string& s) { return s.size(); }

// Read on that iteration through calls that take the copy mutably. Being handed
// the copy is not a write, so it is still reported.
int copy_passed_mutably_on_late_iteration_bad(int n) {
  std::string copied = get_session().getBeginString();
  int acc = 0;
  for (int j = 0; j < n; j++) {
    if (j == 5) {
      acc += size_through_mutable_ref(copied);
    }
  }
  return acc;
}

int copy_subscript_read_on_late_iteration_bad(int n) {
  std::string copied = get_session().getBeginString();
  int acc = 0;
  for (int j = 0; j < n; j++) {
    if (j == 5) {
      acc += copied[0];
    }
  }
  return acc;
}

// The copy is made on the first iteration only and dies with it, and its write
// is refuted: the iterations that were cut off never see this copy, so it is
// still reported.
int copy_made_on_first_iteration_refuted_write_bad(int n) {
  if (n < 1) {
    return 0;
  }
  int acc = 0;
  for (int j = 0; j < n; j++) {
    if (j == 0) {
      std::string copied = get_session().getBeginString();
      if (n < 0) {
        copied = get_session().getBeginString();
      }
      acc += copied.size();
    }
  }
  return acc;
}

// A copy made inside the loop and written on the sixth iteration: a copy made
// in the loop is not followed into the iterations that were cut off.
int FP_copy_made_in_loop_written_on_late_iteration_ok(int n) {
  int acc = 0;
  for (int j = 0; j < n; j++) {
    std::string copied = get_session().getBeginString();
    if (j == 5) {
      copied = get_session().getBeginString();
    }
    acc += copied.size();
  }
  return acc;
}

// Written on a late iteration that then leaves the loop: the write is not on
// the loop's cycle, so it is not treated as part of the loop that was cut off.
int FP_copy_written_on_late_iteration_then_break_ok(int n) {
  std::string copied = get_session().getBeginString();
  for (int j = 0; j < n; j++) {
    if (j == 5) {
      copied = get_session().getBeginString();
      break;
    }
  }
  return copied.size();
}

// Written on the last iteration the analysis unrolls: that write is reached,
// but the state it leaves only flows into the iteration that is cut off.
int FP_copy_written_on_last_unrolled_iteration_ok(int n) {
  std::string copied = get_session().getBeginString();
  for (int j = 0; j < n; j++) {
    if (j == 3) {
      copied = get_session().getBeginString();
    }
  }
  return copied.size();
}

// Every iteration of this loop fits in what the analysis unrolls, so stopping
// it loses no state: the write is refuted, not abandoned, and the copy is
// still reported.
int copy_refuted_write_in_short_loop_bad() {
  std::string copied = get_session().getBeginString();
  for (int j = 0; j < 2; j++) {
    if (j < 0) {
      copied = get_session().getBeginString();
    }
  }
  return copied.size();
}

// A loop that is cut off but never touches the copy, then a write after it
// that is refuted. That write is not in the loop, so nothing says it was
// abandoned: the copy is still reported.
int copy_refuted_write_after_cut_off_loop_bad(int n) {
  if (n <= 0) {
    return 0;
  }
  std::string copied = get_session().getBeginString();
  int acc = 0;
  for (int j = 0; j < n; j++) {
    acc += j;
  }
  if (n < 0) {
    copied = get_session().getBeginString();
  }
  return copied.size() + acc;
}

// The copy's whole scope ends before an inner loop that is cut off, and the
// enclosing loop is not: what the cut-off left out cannot reach the copy, so
// its refuted write is not abandoned and the copy is still reported.
int copy_refuted_write_before_cut_off_inner_loop_bad(int n) {
  if (n <= 0) {
    return 0;
  }
  int acc = 0;
  for (int i = 0; i < 1; i++) {
    {
      std::string copied = get_session().getBeginString();
      if (i != 0) {
        copied = get_session().getBeginString();
      }
      acc += copied.size();
    }
    for (int j = 0; j < n; j++) {
      acc += j;
    }
    if (n > 0) {
      return acc;
    }
  }
  return acc;
}

// The copy and its refuted write are in a loop that converges, beside one that
// is cut off: the cut-off says nothing about the copy's loop.
int copy_refuted_write_beside_cut_off_loop_bad(int n) {
  if (n <= 0) {
    return 0;
  }
  int acc = 0;
  for (int i = 0; i < 1; i++) {
    for (int k = 0; k < 1; k++) {
      std::string copied = get_session().getBeginString();
      if (k != 0) {
        copied = get_session().getBeginString();
      }
      acc += copied.size();
    }
    for (int j = 0; j < n; j++) {
      acc += j;
    }
    if (n > 0) {
      return acc;
    }
  }
  return acc;
}

// The same refuted write, but the loop is cut off before it converges, and the
// iterations it did not unroll cannot be told apart from ones that reach the
// write, so the copy is not reported.
int FN_copy_refuted_write_in_loop_bad(int n) {
  std::string copied = get_session().getBeginString();
  for (int j = 0; j < n; j++) {
    if (j < 0) {
      copied = get_session().getBeginString();
    }
  }
  return copied.size();
}
