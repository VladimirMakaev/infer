/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <initializer_list>
#include <string>
#include <utility>
#include <vector>

// A callee looping over a vector returns null only when the loop runs zero
// times, which cannot happen when the caller's vector has a known positive
// size; the TP controls pass a vector that is empty when the callee runs.
namespace vector_nonempty_end {

const int* first_by_range(const std::vector<int>& v) {
  for (const auto& x : v) {
    return &x;
  }
  return nullptr;
}

const int* first_by_begin_end(const std::vector<int>& v) {
  if (v.begin() != v.end()) {
    return &*v.begin();
  }
  return nullptr;
}

int sum(const std::vector<int>& v) {
  int n = 0;
  for (const auto& x : v) {
    n += x;
  }
  return n;
}

int literal_list_ok() { return *first_by_range({1, 2, 3}); }

int local_list_ok() {
  std::vector<int> v{1, 2, 3};
  return *first_by_range(v);
}

int begin_end_ok() {
  std::vector<int> v{1, 2, 3};
  return *first_by_begin_end(v);
}

int pushed_ok() {
  std::vector<int> v;
  v.push_back(1);
  return *first_by_range(v);
}

int copied_ok() {
  std::vector<int> v{1, 2};
  std::vector<int> copy(v);
  return *first_by_range(copy);
}

int moved_ok() {
  std::vector<int> v{1, 2};
  std::vector<int> moved(std::move(v));
  return *first_by_range(moved);
}

int assigned_list_ok() {
  std::vector<int> v;
  v = {1, 2};
  return *first_by_range(v);
}

int assign_list_ok() {
  std::vector<int> v;
  v.assign({1, 2});
  return *first_by_range(v);
}

int popped_not_empty_ok() {
  std::vector<int> v{1, 2, 3};
  v.pop_back();
  return *first_by_range(v);
}

int default_constructed_bad() {
  std::vector<int> v;
  return *first_by_range(v);
}

int empty_list_bad() {
  std::vector<int> v(std::initializer_list<int>{});
  return *first_by_range(v);
}

int cleared_bad() {
  std::vector<int> v{1, 2, 3};
  v.clear();
  return *first_by_range(v);
}

int resized_to_zero_bad() {
  std::vector<int> v{1, 2, 3};
  v.resize(0);
  return *first_by_range(v);
}

int popped_to_empty_bad() {
  std::vector<int> v{1};
  v.pop_back();
  return *first_by_range(v);
}

int erased_to_empty_bad() {
  std::vector<int> v{1};
  v.erase(v.begin());
  return *first_by_range(v);
}

int moved_from_bad() {
  std::vector<int> v{1, 2};
  std::vector<int> moved(std::move(v));
  return *first_by_range(v);
}

// More elements than the callee's loop is unrolled for: its paths still apply,
// so the bug after the call is reported.
int after_loop_over_ten_bad() {
  std::vector<int> v{1, 2, 3, 4, 5, 6, 7, 8, 9, 10};
  sum(v);
  int* p = nullptr;
  return *p;
}

// posix_spawn's shape: argv comes from a vector of strings and ends with null
int run(const char* file, char* const argv[]) __attribute__((nonnull(1)));

int run_with_args(const std::vector<std::string>& args) {
  std::vector<char*> argv;
  for (const auto& a : args) {
    argv.push_back(const_cast<char*>(a.c_str()));
  }
  argv.push_back(nullptr);
  return run(argv[0], argv.data());
}

int run_literal_list_ok() { return run_with_args({"tool", "--flag"}); }

int run_no_args_bad() { return run_with_args({}); }

int run_null_file_bad() {
  char* argv[] = {nullptr};
  return run(argv[0], argv);
}

}  // namespace vector_nonempty_end
