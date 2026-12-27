/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <climits>
#include <memory>
#include <mutex>
#include <utility>
#include <vector>

namespace unnecessary_copy_unsigned_callee_path {

unsigned input();
int flag();

struct Box {
  std::vector<int> items;
};

// n + 1 cannot wrap below, so with cap == 0 the test n + 1 <= cap is never
// true: only the returns of 0 are feasible
static int fits(unsigned cap) {
  unsigned n = input();
  if (n == UINT_MAX) {
    return 0;
  }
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

class Keeper {
  std::vector<int> items_;

 public:
  explicit Keeper(std::vector<int> items) : items_(std::move(items)) {}
  int size() const { return items_.size(); }
};

// the copy into the by-value argument could be a move: items is modified and
// read after it only on a path that fits(0) rules out
int intermediate_source_modified_on_infeasible_path_bad() {
  std::vector<int> items{42};
  Keeper k(items);
  if (fits(0)) {
    items.push_back(1);
    return k.size() + items.size();
  }
  return k.size();
}

// fits(1) returns 1 when n == 0, so items can be modified and read after the
// copy, and a move would be wrong
int intermediate_source_modified_on_feasible_path_ok() {
  std::vector<int> items{42};
  Keeper k(items);
  if (fits(1)) {
    items.push_back(1);
    return k.size() + items.size();
  }
  return k.size();
}

} // namespace unnecessary_copy_unsigned_callee_path
