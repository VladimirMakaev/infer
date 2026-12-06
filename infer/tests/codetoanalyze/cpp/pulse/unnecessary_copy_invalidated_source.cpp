/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <string>
#include <vector>

// The advice for a copy of a vector element into a variable is to bind a
// reference to the element instead. A reference to the element dangles once
// the vector reallocates or drops it, so the copy is needed when it is read
// after that.

namespace unnecessary_copy_invalidated_source {

int push_back_before_read_ok(std::vector<std::string>& v) {
  std::string s = v[0];
  v.push_back("x");
  return s.size();
}

int emplace_back_before_read_ok(std::vector<std::string>& v) {
  std::string s = v[0];
  v.emplace_back("x");
  return s.size();
}

int erase_before_read_ok(std::vector<std::string>& v) {
  std::string s = v[1];
  v.erase(v.begin());
  return s.size();
}

// clear() also destroys the element, which already counts as modifying the
// source
int clear_before_read_ok(std::vector<std::string>& v) {
  std::string s = v[0];
  v.clear();
  return s.size();
}

int resize_before_read_ok(std::vector<std::string>& v) {
  std::string s = v[0];
  v.resize(10);
  return s.size();
}

int reserve_beyond_capacity_before_read_ok(std::vector<std::string>& v) {
  std::string s = v[0];
  v.reserve(v.capacity() + 1);
  return s.size();
}

// shrinking may give up the spare capacity seen before
int push_back_after_shrink_to_fit_before_read_ok(std::vector<std::string>& v) {
  if (v.size() == 0 || v.size() + 1 >= v.capacity()) {
    return 0;
  }
  v.shrink_to_fit();
  std::string s = v[0];
  v.push_back("x");
  return s.size();
}

// a copy of the vector does not keep its spare capacity
int push_back_on_copy_of_vector_with_spare_capacity_before_read_ok(
    std::vector<std::string>& v) {
  if (v.size() == 0 || v.size() >= v.capacity()) {
    return 0;
  }
  std::vector<std::string> w = v;
  std::string s = w[0];
  w.push_back("x");
  return s.size();
}

int push_back_on_one_branch_before_read_ok(std::vector<std::string>& v,
                                           bool c) {
  std::string s = v[0];
  if (c) {
    v.push_back("x");
  }
  return s.size();
}

struct Record {
  std::string name;
  int id;
};

int field_of_copy_read_after_push_back_ok(std::vector<Record>& v) {
  Record r = v[0];
  v.push_back(Record{});
  return r.id;
}

int copy_passed_on_after_push_back_ok(std::vector<std::string>& v,
                                      std::vector<std::string>& w) {
  std::string s = v[0];
  v.push_back("x");
  w.push_back(s);
  return 0;
}

int reference_to_copy_taken_after_push_back_ok(std::vector<std::string>& v) {
  std::string s = v[0];
  v.push_back("x");
  const std::string& r = s;
  return r.size();
}

// a reference or a pointer to the copy reads the copy
int reference_to_copy_read_after_push_back_ok(std::vector<std::string>& v) {
  std::string s = v[0];
  const std::string& r = s;
  v.push_back("x");
  return r.size();
}

int pointer_to_copy_read_after_push_back_ok(std::vector<std::string>& v) {
  std::string s = v[0];
  const std::string* p = &s;
  v.push_back("x");
  return p->size();
}

int read_pointer(const std::string* p) { return p->size(); }

int copy_read_by_callee_after_push_back_ok(std::vector<std::string>& v) {
  std::string s = v[0];
  v.push_back("x");
  return read_pointer(&s);
}

int reference_to_field_of_copy_read_after_push_back_ok(std::vector<Record>& v) {
  Record r = v[0];
  const int& id = r.id;
  v.push_back(Record{});
  return id;
}

void push_back_in_callee(std::vector<std::string>& v) { v.push_back("x"); }

int push_back_in_callee_before_read_ok(std::vector<std::string>& v) {
  std::string s = v[0];
  push_back_in_callee(v);
  return s.size();
}

// the last read of the copy precedes the invalidation, so a reference would
// have been fine
int push_back_after_last_read_bad(std::vector<std::string>& v) {
  std::string s = v[0];
  int n = s.size();
  v.push_back("x");
  return n;
}

int push_back_after_last_read_in_loop_bad(std::vector<std::string>& v, int n) {
  int total = 0;
  for (int i = 0; i < n; i++) {
    std::string s = v[0];
    total += s.size();
    v.push_back("x");
  }
  return total;
}

int reference_to_copy_last_read_before_push_back_bad(
    std::vector<std::string>& v) {
  std::string s = v[0];
  const std::string& r = s;
  int n = r.size();
  v.push_back("x");
  return n;
}

// taking the address of the copy is not reading it
int address_of_copy_taken_after_push_back_bad(std::vector<std::string>& v) {
  std::string s = v[0];
  const std::string* p = &s;
  int n = p->size();
  v.push_back("x");
  p = &s;
  return n;
}

int push_back_and_read_on_exclusive_branches_bad(std::vector<std::string>& v,
                                                 bool c) {
  std::string s = v[0];
  int n = 0;
  if (c) {
    v.push_back("x");
  }
  if (!c) {
    n = s.size();
  }
  return n;
}

// None of these reallocates, so a reference to the element would stay valid
// and the copy could be avoided, but Pulse cannot show that the storage is
// kept, so the advice is withheld.
int FN_reserve_to_capacity_before_read_bad(std::vector<std::string>& v) {
  std::string s = v[0];
  v.reserve(v.capacity());
  return s.size();
}

int FN_push_back_with_spare_capacity_before_read_bad(
    std::vector<std::string>& v) {
  if (v.size() == 0 || v.size() >= v.capacity()) {
    return 0;
  }
  std::string s = v[0];
  v.push_back("x");
  return s.size();
}

int FN_shrink_to_fit_full_vector_before_read_bad() {
  std::vector<std::string> v{"a"};
  v.resize(v.capacity());
  std::string s = v[0];
  v.shrink_to_fit();
  return s.size();
}

int FN_erase_last_then_reserve_capacity_before_read_bad() {
  std::vector<std::string> v{"a", "b"};
  auto capacity = v.capacity();
  std::string s = v[0];
  v.erase(v.end() - 1);
  v.reserve(capacity);
  return s.size();
}

int ignore_pointer(const std::string*) { return 7; }

// the callee never reads the copy
int address_passed_to_callee_ignoring_it_after_push_back_bad(
    std::vector<std::string>& v) {
  std::string s = v[0];
  int n = s.size();
  v.push_back("x");
  return n + ignore_pointer(&s);
}

int no_invalidation_bad(std::vector<std::string>& v) {
  std::string s = v[0];
  return s.size();
}

int other_vector_pushed_back_bad(std::vector<std::string>& v,
                                 std::vector<std::string>& w) {
  std::string s = v[0];
  w.push_back("x");
  return s.size();
}

int const_vector_bad(const std::vector<std::string>& v,
                     std::vector<std::string>& w) {
  std::string s = v[0];
  w.push_back("x");
  return s.size();
}

std::vector<std::string> make_vector();

// the advice is to move from the element, which the invalidation does not
// affect
int copy_assignment_read_after_push_back_bad() {
  std::vector<std::string> v = make_vector();
  std::string s;
  s = v[0];
  v.push_back("x");
  return s.size();
}

int conditional_arm_read_after_push_back_bad(bool c) {
  std::vector<std::string> v = make_vector();
  std::string s = c ? v[0] : std::string("y");
  v.push_back("x");
  return s.size();
}

void push_back_then_read(std::vector<std::string>& v,
                         const std::string& s,
                         int& n) {
  v.push_back("x");
  n = s.size();
}

// the callee reads the copy after growing the vector, but the call only shows
// that the copy is passed to it while the element is still valid
int FP_push_back_then_read_in_one_callee_ok(std::vector<std::string>& v) {
  std::string s = v[0];
  int n;
  push_back_then_read(v, s, n);
  return n;
}

} // namespace unnecessary_copy_invalidated_source
