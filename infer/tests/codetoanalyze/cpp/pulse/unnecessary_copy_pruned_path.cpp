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
// never explores it. Only what that loop does with the copy changes. The copy
// reports only when the call in the loop is taken to leave it unmodified.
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

// A direct call to a callee with a const formal is taken to only read the copy.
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

// FN: a const formal in a function pointer's prototype is no evidence that the
// call only reads the copy (the writing callbacks below have one). Nothing here
// proves that it does: the target is unknown, so there is no summary of it, and
// no effect guarantee applies. The call counts as a possible write.
int FN_copy_read_through_const_ref_fn_ptr_in_unexplored_loop_bad(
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

// FN: the same with a pointer to const, for the same missing evidence.
int FN_copy_read_through_const_ptr_fn_ptr_in_unexplored_loop_bad(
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

struct ConstStringReader {
  void read(const std::string&) const;
};

// FN: likewise through a pointer to member function, whose prototype SIL does
// not even keep (the pointer is typed void).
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

// A function pointer taking the copy by non-const reference or pointer, or as a
// variadic argument, may write it.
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

// Callees that write the copy through a const formal: by a const_cast, through
// a mutable field, and through an ordinary pointer member of the copy, which
// its copy constructor points at the copy's own field.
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

struct CounterPointingIntoItself {
  std::string label;
  int value;
  int* state;

  explicit CounterPointingIntoItself(int start) : value(start), state(&value) {}
  CounterPointingIntoItself(const CounterPointingIntoItself& rhs)
      : label(rhs.label), value(rhs.value), state(&value) {}
};

const CounterPointingIntoItself& get_counter_pointing_into_itself();
void inspect_counter_pointing_into_itself(const CounterPointingIntoItself&);
void bump_through_pointer_member(const CounterPointingIntoItself& counter) {
  ++*counter.state;
}

// The same writes through a function pointer stay silent, as must anything the
// target could write through a const formal.
int copy_written_through_const_cast_fn_ptr_in_unexplored_loop_ok(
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

int mutable_field_of_copy_written_through_fn_ptr_in_unexplored_loop_ok(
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

int copy_written_through_pointer_member_fn_ptr_in_unexplored_loop_ok(
    void (*fp)(const CounterPointingIntoItself&),
    unsigned int iterations,
    int a,
    int b,
    int c,
    int d,
    int e,
    int f) {
  DROP_DISJUNCTS_THEN_ABANDON_ITERATIONS
  CounterPointingIntoItself copied = get_counter_pointing_into_itself();
  inspect_counter_pointing_into_itself(copied);
  for (unsigned int j = 0; j < iterations; j++) {
    fp(copied);
  }
  return copied.value + acc;
}

// Also when the pointer is bound to a known writing function in this procedure.
int copy_written_through_locally_bound_fn_ptr_in_unexplored_loop_ok(
    unsigned int iterations, int a, int b, int c, int d, int e, int f) {
  DROP_DISJUNCTS_THEN_ABANDON_ITERATIONS
  LabelWithUseCount copied = get_label_with_use_count();
  inspect_label_with_use_count(copied);
  auto fp = count_use_through_const_ref;
  for (unsigned int j = 0; j < iterations; j++) {
    fp(copied);
  }
  return copied.uses + acc;
}

int pass_writing_targets_to_fn_ptr_tests(
    unsigned int n, int a, int b, int c, int d, int e, int f) {
  return copy_written_through_const_cast_fn_ptr_in_unexplored_loop_ok(
             append_through_const_view, n, a, b, c, d, e, f) +
         mutable_field_of_copy_written_through_fn_ptr_in_unexplored_loop_ok(
             count_use_through_const_ref, n, a, b, c, d, e, f) +
         copy_written_through_pointer_member_fn_ptr_in_unexplored_loop_ok(
             bump_through_pointer_member, n, a, b, c, d, e, f);
}

// FP: a direct call is judged by the callee's formals, even when its body is
// visible: a const one is taken to only read the copy, so a write through a
// const_cast or a mutable field goes unseen and the copy is reported.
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
