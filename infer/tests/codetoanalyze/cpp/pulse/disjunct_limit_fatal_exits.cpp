/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <vector>

extern "C" void exit(int status);

// When disjuncts that ended by leaving the program, through a [[noreturn]] call or [exit], take
// every slot of the disjunct limit, nothing after the calls is explored. The copies made before them
// are still checked: the code after the cut must not modify the copy or name its source, directly or
// through an alias.
namespace disjunct_limit_fatal_exits {

[[noreturn]] void fatal_error(const char* message);

// Shaped like a format-string checker: one path returns and every error path ends in a
// [[noreturn]] call, so its summary has one path that continues and twelve fatal exits. The exits
// depend on the argument, so callers that pass their own parameters keep them apart.
void check_spec(int spec) {
  if (spec == 1) fatal_error("1");
  if (spec == 2) fatal_error("2");
  if (spec == 3) fatal_error("3");
  if (spec == 4) fatal_error("4");
  if (spec == 5) fatal_error("5");
  if (spec == 6) fatal_error("6");
  if (spec == 7) fatal_error("7");
  if (spec == 8) fatal_error("8");
  if (spec == 9) fatal_error("9");
  if (spec == 10) fatal_error("10");
  if (spec == 11) fatal_error("11");
  if (spec == 12) fatal_error("12");
}

// the same checker, leaving the program in an orderly way: not a fatal exit, but nothing to run
// after it either
void check_spec_or_exit(int spec) {
  if (spec == 1) exit(1);
  if (spec == 2) exit(2);
  if (spec == 3) exit(3);
  if (spec == 4) exit(4);
  if (spec == 5) exit(5);
  if (spec == 6) exit(6);
  if (spec == 7) exit(7);
  if (spec == 8) exit(8);
  if (spec == 9) exit(9);
  if (spec == 10) exit(10);
  if (spec == 11) exit(11);
  if (spec == 12) exit(12);
}

void check_not_null(int* p) {
  if (p == nullptr) fatal_error("null");
}

int* null_or_valid(int x) {
  static int value;
  return x ? &value : nullptr;
}

// one call leaves room under the limit: explored and reported
void deref_after_one_check_bad(int a) {
  check_spec(a);
  int* p = nullptr;
  *p = 42;
}

// 1 + 12 + 12 disjuncts after the second call: the fatal exits take every slot, and the
// dereference after the calls is not explored
void FN_deref_after_two_checks_bad(int a, int b) {
  check_spec(a);
  check_spec(b);
  int* p = nullptr;
  *p = 42;
}

void FN_deref_after_three_checks_bad(int a, int b, int c) {
  check_spec(a);
  check_spec(b);
  check_spec(c);
  int* p = nullptr;
  *p = 42;
}

int copy_after_two_checks_bad(const std::vector<int>& source, int a, int b) {
  auto copy = source; // only read below
  check_spec(a);
  check_spec(b);
  return copy.size();
}

int copy_modified_after_two_checks_ok(const std::vector<int>& source, int a, int b) {
  auto copy = source;
  check_spec(a);
  check_spec(b);
  copy.push_back(1);
  return copy[0];
}

void FN_deref_after_two_exiting_checks_bad(int a, int b) {
  check_spec_or_exit(a);
  check_spec_or_exit(b);
  int* p = nullptr;
  *p = 42;
}

int copy_after_two_exiting_checks_bad(const std::vector<int>& source, int a, int b) {
  auto copy = source; // only read below
  check_spec_or_exit(a);
  check_spec_or_exit(b);
  return copy.size();
}

void mutate_if_two(std::vector<int>& v, int x) {
  if (x == 2) v.push_back(1);
}

// the code after the checks mutates the copy where [flag == 0]
int copy_mutated_if_flag_unset_ok(const std::vector<int>& source, int a, int b, int flag) {
  auto copy = source;
  check_spec(a);
  check_spec(b);
  int x = flag ? 1 : 2;
  mutate_if_two(copy, x);
  return copy.size();
}

// the null case of [p] is not explored past the two checks either...
void FN_deref_maybe_null_after_two_checks_bad(int x, int a, int b) {
  int* p = null_or_valid(x);
  check_spec(a);
  check_spec(b);
  *p = 42;
}

// ...and nothing is reported where the null case stops in [check_not_null] first
void deref_checked_after_two_checks_ok(int x, int a, int b) {
  int* p = null_or_valid(x);
  check_spec(a);
  check_spec(b);
  check_not_null(p);
  *p = 42;
}

// [write_unless_checked] ends with 1 + 12 stopped paths, one of which writes through [p] first, and
// [check_spec] adds 12 more to the one that returns: the write through [p] still reaches callers
void write_unless_checked(int a, int* p) {
  if (a == 1) fatal_error("1");
  if (a == 2) fatal_error("2");
  if (a == 3) fatal_error("3");
  if (a == 4) fatal_error("4");
  if (a == 5) fatal_error("5");
  if (a == 6) fatal_error("6");
  if (a == 7) fatal_error("7");
  if (a == 8) fatal_error("8");
  if (a == 9) fatal_error("9");
  if (a == 10) fatal_error("10");
  if (a == 11) fatal_error("11");
  if (a == 12) {
    *p = 42;
    fatal_error("12");
  }
}

void write_then_check(int a, int b, int* p) {
  write_unless_checked(a, p);
  check_spec(b);
}

void null_written_through_wrapper_bad(int a, int b) { write_then_check(a, b, nullptr); }

void null_written_directly_bad(int a) { write_unless_checked(a, nullptr); }

void valid_written_through_wrapper_ok(int a, int b) {
  int x = 0;
  write_then_check(a, b, &x);
}

// Applying [two_checks] must not drop the caller's latent writes: with [c == 1] the first write must
// be reported.
void require_not_100(int c) {
  if (c == 100) fatal_error("100");
}

void write_if_k(int c, int k, int* p) {
  if (c == k) *p = k;
}

void two_checks(int a, int b) {
  check_spec(a);
  check_spec(b);
}

// 1 + 11 stopped disjuncts before the call, which brings stopped paths of its own
void latent_writes_then_two_checks(int c, int b) {
  require_not_100(c);
  write_if_k(c, 1, nullptr);
  write_if_k(c, 2, nullptr);
  write_if_k(c, 3, nullptr);
  write_if_k(c, 4, nullptr);
  write_if_k(c, 5, nullptr);
  write_if_k(c, 6, nullptr);
  write_if_k(c, 7, nullptr);
  write_if_k(c, 8, nullptr);
  write_if_k(c, 9, nullptr);
  write_if_k(c, 10, nullptr);
  write_if_k(c, 11, nullptr);
  two_checks(13, b);
}

// one write fewer
void fewer_latent_writes_then_two_checks(int c, int b) {
  require_not_100(c);
  write_if_k(c, 1, nullptr);
  write_if_k(c, 2, nullptr);
  write_if_k(c, 3, nullptr);
  write_if_k(c, 4, nullptr);
  write_if_k(c, 5, nullptr);
  write_if_k(c, 6, nullptr);
  write_if_k(c, 7, nullptr);
  write_if_k(c, 8, nullptr);
  write_if_k(c, 9, nullptr);
  write_if_k(c, 10, nullptr);
  two_checks(13, b);
}

void null_written_before_two_checks_bad() { latent_writes_then_two_checks(1, 0); }

void fewer_nulls_written_before_two_checks_bad() { fewer_latent_writes_then_two_checks(1, 0); }

// Past the checks below nothing is explored, and the code there reads or writes the object for one
// value of [flag]: each check of a copy must see that access in the code. The [_if_flag_set_]
// mirrors put the access on the other value, and the one-check variants are explored.

int consume(std::vector<int> v) {
  v.push_back(0);
  return v.size();
}

// the parameter could only be a const reference if no path modified it
int param_mutated_if_flag_unset_ok(std::vector<int> v, int a, int b, int flag) {
  check_spec(a);
  check_spec(b);
  int x = flag ? 1 : 2;
  mutate_if_two(v, x);
  return v.size();
}

int param_mutated_if_flag_set_ok(std::vector<int> v, int a, int b, int flag) {
  check_spec(a);
  check_spec(b);
  int x = flag ? 2 : 1;
  mutate_if_two(v, x);
  return v.size();
}

int param_mutated_after_one_check_ok(std::vector<int> v, int a, int flag) {
  check_spec(a);
  int x = flag ? 1 : 2;
  mutate_if_two(v, x);
  return v.size();
}

int param_read_only_after_one_check_bad(std::vector<int> v, int a) {
  check_spec(a);
  return v.size();
}

// parameters are not checked when no path reaches the end of the procedure
int FN_param_read_only_after_two_checks_bad(std::vector<int> v, int a, int b) {
  check_spec(a);
  check_spec(b);
  return v.size();
}

// moving into the intermediate is only right if the source is not read again
int intermediate_source_read_if_flag_unset_ok(int a, int b, int flag) {
  std::vector<int> source{1, 2, 3};
  int r = consume(source);
  check_spec(a);
  check_spec(b);
  int x = flag ? 1 : 2;
  if (x == 2) r += source.size();
  return r;
}

int intermediate_source_read_if_flag_set_ok(int a, int b, int flag) {
  std::vector<int> source{1, 2, 3};
  int r = consume(source);
  check_spec(a);
  check_spec(b);
  int x = flag ? 2 : 1;
  if (x == 2) r += source.size();
  return r;
}

int intermediate_source_read_after_one_check_ok(int a, int flag) {
  std::vector<int> source{1, 2, 3};
  int r = consume(source);
  check_spec(a);
  int x = flag ? 1 : 2;
  if (x == 2) r += source.size();
  return r;
}

int intermediate_source_dead_after_two_checks_bad(int a, int b) {
  std::vector<int> source{1, 2, 3};
  int r = consume(source);
  check_spec(a);
  check_spec(b);
  return r;
}

// the source is only named through an alias after the cut
int intermediate_source_read_through_alias_after_two_checks_ok(int a, int b) {
  std::vector<int> source{1, 2, 3};
  const auto& alias = source;
  int r = consume(source);
  check_spec(a);
  check_spec(b);
  return r + alias.size();
}

// a write through a reference does not name the copy
int alias_written_if_flag_unset_ok(const std::vector<int>& source, int a, int b, int flag) {
  auto copy = source;
  auto& alias = copy;
  check_spec(a);
  check_spec(b);
  int x = flag ? 1 : 2;
  if (x == 2) alias.push_back(1);
  return copy.size();
}

int alias_written_if_flag_set_ok(const std::vector<int>& source, int a, int b, int flag) {
  auto copy = source;
  auto& alias = copy;
  check_spec(a);
  check_spec(b);
  int x = flag ? 2 : 1;
  if (x == 2) alias.push_back(1);
  return copy.size();
}

int alias_written_after_one_check_ok(const std::vector<int>& source, int a, int flag) {
  auto copy = source;
  auto& alias = copy;
  check_spec(a);
  int x = flag ? 1 : 2;
  if (x == 2) alias.push_back(1);
  return copy.size();
}

// only read through the reference, but past the cut the code cannot show that an alias is not
// written, so an aliased copy is not reported there
int FN_copy_read_through_alias_after_two_checks_bad(const std::vector<int>& source, int a, int b) {
  auto copy = source;
  const auto& alias = copy;
  check_spec(a);
  check_spec(b);
  return alias.size();
}

// moving into the field is only right if the source is not read again
struct FieldSourceReadIfFlagUnsetOk {
  std::vector<int> f_;
  int n_ = 0;
  FieldSourceReadIfFlagUnsetOk(std::vector<int> v, int a, int b, int flag) : f_(v) {
    check_spec(a);
    check_spec(b);
    int x = flag ? 1 : 2;
    if (x == 2) n_ = v.size();
  }
};

struct FieldSourceReadIfFlagSetOk {
  std::vector<int> f_;
  int n_ = 0;
  FieldSourceReadIfFlagSetOk(std::vector<int> v, int a, int b, int flag) : f_(v) {
    check_spec(a);
    check_spec(b);
    int x = flag ? 2 : 1;
    if (x == 2) n_ = v.size();
  }
};

struct FieldSourceReadAfterOneCheckOk {
  std::vector<int> f_;
  int n_ = 0;
  FieldSourceReadAfterOneCheckOk(std::vector<int> v, int a, int flag) : f_(v) {
    check_spec(a);
    int x = flag ? 1 : 2;
    if (x == 2) n_ = v.size();
  }
};

struct FieldSourceDeadAfterTwoChecksBad {
  std::vector<int> f_;
  FieldSourceDeadAfterTwoChecksBad(std::vector<int> v, int a, int b) : f_(v) {
    check_spec(a);
    check_spec(b);
  }
};

// the exits that each iteration adds take every slot at the loop head, and the dereference after
// the loop is not explored
void FN_deref_after_many_exits_in_loop_bad(int a, int b) {
  int k = 0;
  while (k < 3) {
    check_spec(a);
    check_spec(b);
    k++;
  }
  int* p = nullptr;
  *p = 42;
}

} // namespace disjunct_limit_fatal_exits
