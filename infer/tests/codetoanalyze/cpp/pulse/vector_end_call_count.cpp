/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <list>
#include <vector>

namespace vector_end_call_count {

// A callee path selected by a count or a mode that the caller computed from its own inputs: the
// requirement holds when the caller's values select that path, and only then.

template <class It>
void step(It& it, long count) {
  if (count >= 0) {
    for (; count > 0; --count)
      ++it;
  } else {
    for (; count < 0; ++count)
      --it;
  }
}

template <class It>
It back(It it, long count) {
  step(it, -count);
  return it;
}

void direct_bad(std::list<int>& values) {
  auto it = values.end();
  step(it, 1);
}

void back_ok(std::list<int>& values) {
  if (!values.empty()) {
    back(values.end(), 1);
  }
}

void back_bad(std::list<int>& values) { back(values.end(), -1); }

void step_by_difference(std::list<int>& values, long n, long size) {
  if (n == size) {
    auto it = values.end();
    step(it, n - size);
  }
}

void step_by_difference_ok(std::list<int>& values) { step_by_difference(values, 2, 2); }

// steps forward from end() on every path that reaches the step
void guarded_step_by_difference_bad(std::list<int>& values, long n, long size) {
  if (n > size) {
    auto it = values.end();
    step(it, n - size);
  }
}

int read_with_mode(std::vector<int>::iterator it, long mode) { return mode == 1 ? *it : 0; }

int forward_with_mode(std::vector<int>::iterator it, long mode) {
  return read_with_mode(it, mode + 1);
}

int computed_mode_ok(std::vector<int>& values) { return forward_with_mode(values.end(), -1); }

int computed_mode_bad(std::vector<int>& values) { return forward_with_mode(values.end(), 0); }

int read_with_two_flags(std::vector<int>::iterator it, long tag) {
  long result = (tag == 7) ? 23 : 42;
  return *it + result;
}

int forward_with_unrelated_flag(std::vector<int>::iterator it, long tag) {
  return read_with_two_flags(it, tag + 1);
}

int unrelated_flag_bad(std::vector<int>& values) {
  return forward_with_unrelated_flag(values.end(), 6);
}

} // namespace vector_end_call_count
