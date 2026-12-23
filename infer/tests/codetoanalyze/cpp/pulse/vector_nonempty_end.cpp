/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <cstddef>
#include <initializer_list>
#include <new>
#include <string>
#include <utility>
#include <vector>

// A callee looping over a vector returns null only when the loop runs zero
// times, which cannot happen when the caller built the vector from a non-empty
// initializer list. The `_bad` callers pass a vector that is empty by then, or
// reach a bug that the callee's other paths reach only under conditions.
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

int resized_not_empty_ok() {
  std::vector<int> v{1, 2, 3};
  v.resize(1);
  return *first_by_range(v);
}

std::vector<int> make_list() { return {1, 2}; }

int returned_list_ok() { return *first_by_range(make_list()); }

int default_constructed_bad() {
  std::vector<int> v;
  return *first_by_range(v);
}

int empty_list_bad() {
  std::vector<int> v(std::initializer_list<int>{});
  return *first_by_range(v);
}

int assigned_empty_list_bad() {
  std::vector<int> v{1, 2};
  v = std::initializer_list<int>{};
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

int swapped_with_empty_bad() {
  std::vector<int> v{1, 2};
  std::vector<int> empty;
  v.swap(empty);
  return *first_by_range(v);
}

int copy_assigned_bad(const std::vector<int>& src) {
  std::vector<int> v{1, 2, 3};
  v = src;
  return *first_by_range(v);
}

// The buffer moves out, is emptied and moves back into a vector built at the
// address of the first one, which said that it was not empty.
int reused_slot_resized_bad() {
  alignas(std::vector<int>) unsigned char storage[sizeof(std::vector<int>)];
  std::vector<int>* v = ::new (storage) std::vector<int>{1};
  std::vector<int> saved(std::move(*v));
  saved.resize(0);
  v->~vector();
  v = ::new (storage) std::vector<int>(std::move(saved));
  return *first_by_range(*v);
}

int reused_slot_compared_bad() {
  alignas(std::vector<int>) unsigned char storage[sizeof(std::vector<int>)];
  std::vector<int>* v = ::new (storage) std::vector<int>{1};
  std::vector<int> saved(std::move(*v));
  saved.resize(0);
  v->~vector();
  v = ::new (storage) std::vector<int>(std::move(saved));
  if (v->begin() == v->end()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int reused_slot_cleared_bad() {
  alignas(std::vector<int>) unsigned char storage[sizeof(std::vector<int>)];
  std::vector<int>* v = ::new (storage) std::vector<int>{1};
  std::vector<int> saved(std::move(*v));
  saved.clear();
  v->~vector();
  v = ::new (storage) std::vector<int>(std::move(saved));
  return *first_by_range(*v);
}

int fresh_slot_resized_bad() {
  std::vector<int> v{1};
  std::vector<int> saved(std::move(v));
  saved.resize(0);
  std::vector<int> dest(std::move(saved));
  return *first_by_range(dest);
}

void construct_empty(std::vector<int>* v) { new (v) std::vector<int>(); }

int constructed_in_callee_bad() {
  alignas(std::vector<int>) unsigned char storage[sizeof(std::vector<int>)];
  std::vector<int>* v = ::new (storage) std::vector<int>{1};
  v->~vector();
  construct_empty(v);
  if (v->begin() == v->end()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// A guard that proved two elements still holds after one is removed.
int guarded_pop_ok(std::vector<int>& v) {
  auto first = v.begin();
  if (first == v.end() || ++first == v.end()) {
    return 0;
  }
  v.pop_back();
  if (v.begin() == v.end()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int guarded_pop_bad(std::vector<int>& v) {
  if (v.begin() == v.end()) {
    return 0;
  }
  v.pop_back();
  if (v.begin() == v.end()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int guarded_resize_ok(std::vector<int>& v, unsigned n) {
  if (n == 0 || n > v.size() || v.begin() == v.end()) {
    return 0;
  }
  v.resize(n);
  if (v.begin() == v.end()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int nested_loops(const std::vector<int>& v) {
  int n = 0;
  for (const auto& x : v) {
    for (int i = 0; i < 2; ++i) {
      n += x;
    }
  }
  int* p = nullptr;
  return *p + n;
}

// The inner loop uses up the unrolling of the callee before one iteration of
// the outer loop ends, so only the zero-iteration path reaches the bug: the
// call is applied as if the size of the vector were unknown.
int after_nested_loops_bad() {
  std::vector<int> v{1};
  return nested_loops(v);
}

int nested_long_loops(const std::vector<int>& v) {
  int n = 0;
  for (const auto& x : v) {
    for (int i = 0; i < 100; ++i) {
      n += x;
    }
  }
  int* p = nullptr;
  return *p + n;
}

int after_nested_long_loops_bad() { return nested_long_loops({1}); }

extern int threshold;

int count_above(const std::vector<int>& v) {
  int n = 0;
  for (const auto& x : v) {
    if (x > threshold) {
      n++;
    }
  }
  return n;
}

// Every non-empty path through the callee depends on [threshold], so only the
// zero-iteration path reaches the bug after the call without a condition: the
// call is applied as if the size were unknown.
int after_branching_callee_bad() {
  std::vector<int> v{1, 2};
  count_above(v);
  int* p = nullptr;
  return *p;
}

bool contains(const std::vector<int>& v, int k) {
  for (const auto& x : v) {
    if (x == k) {
      return true;
    }
  }
  return false;
}

void after_branching_on_parameter_bad(int k) {
  std::vector<int> v{1, 2};
  int* p = nullptr;
  if (contains(v, k)) {
    *p = 1;
  } else {
    *p = 2;
  }
}

const int* find_ptr(const std::vector<int>& v, int k) {
  for (const auto& x : v) {
    if (x == k) {
      return &x;
    }
  }
  return nullptr;
}

// the callee also returns null after a full loop, but only under conditions on
// [k], so the call is applied as if the size were unknown
int find_unknown_bad(int k) {
  std::vector<int> v{1, 2, 3};
  return *find_ptr(v, k);
}

// every path of the callee continues without a condition on the caller: the
// size of the vector holds, and the bug after the call is still reported
int after_first_element_bad() {
  std::vector<int> v{1, 2, 3};
  first_by_range(v);
  int* p = nullptr;
  return *p;
}

int crash_if_empty_else_count_above(const std::vector<int>& v) {
  int n = 0;
  bool seen = false;
  for (const auto& x : v) {
    seen = true;
    if (x > threshold) {
      n++;
    }
  }
  if (!seen) {
    int* p = nullptr;
    return *p;
  }
  return n;
}

// Every non-empty path depends on [threshold], so the call is applied as if
// the size were unknown and the zero-iteration path's bug comes back.
int FP_branching_callee_crashing_if_empty_ok() {
  return crash_if_empty_else_count_above({1, 2});
}

// the vector of one iteration is constructed again at the same address
int constructed_again_bad(int n) {
  for (int i = 0; i < n; i++) {
    std::vector<int> v;
    if (i == 0) {
      v = {1};
    } else {
      return *first_by_range(v);
    }
  }
  return 0;
}

// A callee that empties the vector without asking for end() still makes the
// caller forget that it was not empty.
void truncate_to(std::vector<int>& v, std::size_t n) {
  if (n < v.size()) {
    v.resize(n);
  }
}

int truncated_to_zero_in_callee_bad() {
  std::vector<int> v{1, 2, 3};
  truncate_to(v, 0);
  return *first_by_range(v);
}

void remove_positive(std::vector<int>& v) {
  v.erase(std::remove_if(v.begin(), v.end(), [](int x) { return x > 0; }),
          v.end());
}

int filtered_in_callee_bad() {
  std::vector<int> v{1, 2, 3};
  remove_positive(v);
  return *first_by_range(v);
}

void pop(std::vector<int>& v) { v.pop_back(); }

int popped_in_callee_bad() {
  std::vector<int> v{1};
  pop(v);
  return *first_by_range(v);
}

// The callee does not know the size, so it forgets the position, and the size
// of one that the caller knows after the call does not bring the fact back.
int FP_popped_in_callee_not_empty_ok() {
  std::vector<int> v{1, 2};
  pop(v);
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

} // namespace vector_nonempty_end
