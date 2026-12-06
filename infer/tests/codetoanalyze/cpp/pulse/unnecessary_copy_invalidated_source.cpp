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

} // namespace unnecessary_copy_invalidated_source
