/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
#include <mutex>
#include <vector>

namespace unnecessary_copy_unsigned_callee_path {

unsigned input();
int flag();

struct Box {
  std::vector<int> items;
};

// with cap == 0, n + 1 <= cap has no unsigned solution: only the second
// return is feasible
static int fits(unsigned cap) {
  unsigned n = input();
  if (n + 1 <= cap) {
    return 1;
  }
  return 0;
}

// the only modification of the copy is on a path that fits(0) rules out, so
// the copy is never modified
int copy_modified_on_infeasible_path_bad(const Box& b) {
  Box c = b;
  if (fits(0)) {
    c.items.push_back(1);
  }
  return c.items.size();
}

int copy_modified_on_feasible_path_ok(const Box& b) {
  Box c = b;
  if (flag()) {
    c.items.push_back(1);
  }
  return c.items.size();
}

int copy_never_modified_bad(const Box& b) {
  Box c = b;
  return c.items.size();
}

struct Source {
  int id;
};

void observe(const std::shared_ptr<Source>& source);

class Holder {
  std::mutex mutex_;
  std::shared_ptr<Source> source_;
  int state_;

 public:
  // the by-value parameter is dead after the copy: source_ = std::move(source)
  void assign_after_branch_bad(std::shared_ptr<Source> source, int mode) {
    std::lock_guard<std::mutex> lock(mutex_);
    if (mode == 1) {
      state_ = flag();
    } else {
      state_ = 0;
    }
    source_ = source;
  }

  // the same, with a throw on a path that fits(0) rules out
  void assign_after_infeasible_throw_bad(std::shared_ptr<Source> source,
                                         int mode) {
    std::lock_guard<std::mutex> lock(mutex_);
    if (mode == 1) {
      if (fits(0)) {
        throw 1;
      }
      state_ = flag();
    }
    source_ = source;
  }

  // the parameter is read after the copy, so it cannot be moved from
  void assign_then_read_ok(std::shared_ptr<Source> source, int mode) {
    std::lock_guard<std::mutex> lock(mutex_);
    if (mode == 1) {
      if (fits(0)) {
        throw 1;
      }
      state_ = flag();
    }
    source_ = source;
    observe(source);
  }

  // a throw on a feasible path before the copy hides the report, so
  // assign_after_infeasible_throw_bad relies on fits(0) ruling the throw out
  void FN_assign_after_feasible_throw_bad(std::shared_ptr<Source> source,
                                          int mode) {
    std::lock_guard<std::mutex> lock(mutex_);
    if (mode == 1) {
      if (flag()) {
        throw 1;
      }
      state_ = flag();
    }
    source_ = source;
  }
};

} // namespace unnecessary_copy_unsigned_callee_path
