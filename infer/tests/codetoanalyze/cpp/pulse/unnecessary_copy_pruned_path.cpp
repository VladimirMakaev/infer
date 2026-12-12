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

// The tests below have the shape of copy_overwritten_in_unexplored_loop_ok: the
// second loop is the only code after the copy that uses it, and the analysis
// never explores it. Only what that loop does with the copy changes, and the
// copy reports exactly when the loop cannot write it.
#define DROP_DISJUNCTS_THEN_ABANDON_ITERATIONS    \
  int acc = 0;                                    \
  if (a) {                                        \
    acc += 1;                                     \
  }                                               \
  if (b) {                                        \
    acc += 2;                                     \
  }                                               \
  if (c) {                                        \
    acc += 4;                                     \
  }                                               \
  if (d) {                                        \
    acc += 8;                                     \
  }                                               \
  if (e) {                                        \
    acc += 16;                                    \
  }                                               \
  if (f) {                                        \
    acc += 32;                                    \
  }                                               \
  for (unsigned int i = 0; i < iterations; i++) { \
    acc += scale(i);                              \
  }

struct ConstStringReader {
  void read(const std::string&) const;
};

// A loop that only reads the copy cannot be hiding a write to it.
int copy_read_through_direct_const_callee_in_unexplored_loop_bad(
    unsigned int iterations, int a, int b, int c, int d, int e, int f) {
  DROP_DISJUNCTS_THEN_ABANDON_ITERATIONS
  std::string copied = get_session().getBeginString();
  sink(copied);
  for (unsigned int j = 0; j < iterations; j++) {
    sink(copied);
  }
  return copied.size() + acc;
}

// The same read through a function pointer: the formal's const-ness is in the
// pointer's type.
int copy_read_through_const_ref_fn_ptr_in_unexplored_loop_bad(
    void (*fp)(const std::string&),
    unsigned int iterations,
    int a,
    int b,
    int c,
    int d,
    int e,
    int f) {
  DROP_DISJUNCTS_THEN_ABANDON_ITERATIONS
  std::string copied = get_session().getBeginString();
  sink(copied);
  for (unsigned int j = 0; j < iterations; j++) {
    fp(copied);
  }
  return copied.size() + acc;
}

int copy_read_through_const_ptr_fn_ptr_in_unexplored_loop_bad(
    void (*fp)(const std::string*),
    unsigned int iterations,
    int a,
    int b,
    int c,
    int d,
    int e,
    int f) {
  DROP_DISJUNCTS_THEN_ABANDON_ITERATIONS
  std::string copied = get_session().getBeginString();
  sink(copied);
  for (unsigned int j = 0; j < iterations; j++) {
    fp(&copied);
  }
  return copied.size() + acc;
}

// A function pointer taking the copy by non-const reference may write it.
int copy_written_through_ref_fn_ptr_in_unexplored_loop_ok(
    void (*fp)(std::string&),
    unsigned int iterations,
    int a,
    int b,
    int c,
    int d,
    int e,
    int f) {
  DROP_DISJUNCTS_THEN_ABANDON_ITERATIONS
  std::string copied = get_session().getBeginString();
  sink(copied);
  for (unsigned int j = 0; j < iterations; j++) {
    fp(copied);
  }
  return copied.size() + acc;
}

int copy_written_through_ptr_fn_ptr_in_unexplored_loop_ok(
    void (*fp)(std::string*),
    unsigned int iterations,
    int a,
    int b,
    int c,
    int d,
    int e,
    int f) {
  DROP_DISJUNCTS_THEN_ABANDON_ITERATIONS
  std::string copied = get_session().getBeginString();
  sink(copied);
  for (unsigned int j = 0; j < iterations; j++) {
    fp(&copied);
  }
  return copied.size() + acc;
}

// A variadic argument has no formal to say it is only read.
int copy_passed_variadic_through_fn_ptr_in_unexplored_loop_ok(
    void (*fp)(const char*, ...),
    unsigned int iterations,
    int a,
    int b,
    int c,
    int d,
    int e,
    int f) {
  DROP_DISJUNCTS_THEN_ABANDON_ITERATIONS
  std::string copied = get_session().getBeginString();
  sink(copied);
  for (unsigned int j = 0; j < iterations; j++) {
    fp("%p", &copied);
  }
  return copied.size() + acc;
}

// FN: a call through a pointer to member function carries no prototype (the
// pointer is typed void), so the read counts as a possible write.
int FN_copy_read_through_const_member_fn_ptr_in_unexplored_loop_bad(
    void (ConstStringReader::*pm)(const std::string&) const,
    const ConstStringReader& r,
    unsigned int iterations,
    int a,
    int b,
    int c,
    int d,
    int e,
    int f) {
  DROP_DISJUNCTS_THEN_ABANDON_ITERATIONS
  std::string copied = get_session().getBeginString();
  sink(copied);
  for (unsigned int j = 0; j < iterations; j++) {
    (r.*pm)(copied);
  }
  return copied.size() + acc;
}

// FP: a const formal is taken to only read the copy, as Pulse does for a
// callee it cannot see into, and a direct call is judged by the callee's
// prototype even when its body is visible. A callee that writes the copy
// anyway, through a const_cast or a mutable field, goes unseen, and the copy
// is reported although the loop modifies it.
void append_through_const_view(const std::string& view) {
  const_cast<std::string&>(view).append("modified");
}

struct LabelWithUseCount {
  std::string label;
  mutable int uses;
};

const LabelWithUseCount& get_label_with_use_count();
void inspect_label_with_use_count(const LabelWithUseCount&);
void count_use_through_const_ref(const LabelWithUseCount& counted) {
  ++counted.uses;
}

int FP_copy_written_through_const_cast_in_unexplored_loop_ok(
    unsigned int iterations, int a, int b, int c, int d, int e, int f) {
  DROP_DISJUNCTS_THEN_ABANDON_ITERATIONS
  std::string copied = get_session().getBeginString();
  sink(copied);
  for (unsigned int j = 0; j < iterations; j++) {
    append_through_const_view(copied);
  }
  return copied.size() + acc;
}

// The same writes through a function pointer, whose prototype is all there is.
int FP_copy_written_through_const_cast_fn_ptr_in_unexplored_loop_ok(
    void (*fp)(const std::string&),
    unsigned int iterations,
    int a,
    int b,
    int c,
    int d,
    int e,
    int f) {
  DROP_DISJUNCTS_THEN_ABANDON_ITERATIONS
  std::string copied = get_session().getBeginString();
  sink(copied);
  for (unsigned int j = 0; j < iterations; j++) {
    fp(copied);
  }
  return copied.size() + acc;
}

int FP_mutable_field_of_copy_written_in_unexplored_loop_ok(
    unsigned int iterations, int a, int b, int c, int d, int e, int f) {
  DROP_DISJUNCTS_THEN_ABANDON_ITERATIONS
  LabelWithUseCount copied = get_label_with_use_count();
  inspect_label_with_use_count(copied);
  for (unsigned int j = 0; j < iterations; j++) {
    count_use_through_const_ref(copied);
  }
  return copied.uses + acc;
}

int FP_mutable_field_of_copy_written_through_fn_ptr_in_unexplored_loop_ok(
    void (*fp)(const LabelWithUseCount&),
    unsigned int iterations,
    int a,
    int b,
    int c,
    int d,
    int e,
    int f) {
  DROP_DISJUNCTS_THEN_ABANDON_ITERATIONS
  LabelWithUseCount copied = get_label_with_use_count();
  inspect_label_with_use_count(copied);
  for (unsigned int j = 0; j < iterations; j++) {
    fp(copied);
  }
  return copied.uses + acc;
}

int pass_writing_targets_to_fn_ptr_tests(
    unsigned int n, int a, int b, int c, int d, int e, int f) {
  return FP_copy_written_through_const_cast_fn_ptr_in_unexplored_loop_ok(
             append_through_const_view, n, a, b, c, d, e, f) +
         FP_mutable_field_of_copy_written_through_fn_ptr_in_unexplored_loop_ok(
             count_use_through_const_ref, n, a, b, c, d, e, f);
}
