/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <functional>
#include <stdlib.h>
#include <vector>

// Each function copies, then has a branch whose every path stops on an error that aborts, without
// the caller's context deciding yet whether that error is reachable. Those paths never reach the
// join after the branch. Pulse used to let the branch's stopped state make that join forget the
// copy, so the continuing path's copy went unreported.
namespace latent_stop {

struct Arr {
  int arr[2];
  std::vector<int> vec;
};

Arr& get_a_ref() {
  static Arr a;
  return a;
}

int copy_then_null_branch_bad(int* p) {
  auto a = get_a_ref();
  if (p == nullptr) {
    return *p;
  }
  return a.arr[0];
}

void store_through(int* q) { *q = 0; }

// the error comes from a callee's summary rather than from this function
int copy_then_failing_call_bad(int* p) {
  auto a = get_a_ref();
  if (p == nullptr) {
    store_through(p);
  }
  return a.arr[0];
}

// one path of the branch exits, the other fails: neither alone was enough to keep the copy
int copy_then_exit_or_fail_branch_bad(int* p, bool b) {
  auto a = get_a_ref();
  if (p == nullptr) {
    if (b) {
      exit(1);
    }
    *p = 0;
  }
  return a.arr[0];
}

// the continuing path modifies the copy, so the copy is needed
int copy_modified_after_null_branch_ok(int* p) {
  auto a = get_a_ref();
  if (p == nullptr) {
    return *p;
  }
  a.arr[0] = 1;
  return a.arr[0];
}

// A copy into a by-value parameter can be replaced by a move only if its source is not used
// afterwards, on any path. The stopped paths' copies are not needed at the join, but what they did
// with the source still counts.
Arr make_arr();
void consume(Arr a);
void inspect(const Arr& a);

// the source is read again on the path that fails, so moving it into the call would be wrong
int pass_then_read_on_failing_path_ok(int* p) {
  Arr src = make_arr();
  consume(src);
  if (p == nullptr) {
    inspect(src);
    return *p;
  }
  return 0;
}

// the same with a branch that exits or fails after the read
int pass_then_read_before_exit_or_fail_ok(int* p, bool b) {
  Arr src = make_arr();
  consume(src);
  if (p == nullptr) {
    inspect(src);
    if (b) {
      exit(1);
    }
    *p = 0;
  }
  return 0;
}

// nothing reads the source after the call, on any path: a move would do
int pass_then_fail_without_read_bad(int* p) {
  Arr src = make_arr();
  consume(src);
  if (p == nullptr) {
    return *p;
  }
  return 0;
}

// A callback on a path that fails still makes a copy read after it a snapshot: the callback may
// change the copied state, so a reference would not read the value the copy preserved there.
void read_ints(const std::vector<int>& values);

class Notifier {
  std::vector<int> entries_;
  std::function<void()> on_change_;

 public:
  int snapshot_read_after_callback_on_failing_path_ok(int* p) {
    auto snapshot = entries_;
    if (p == nullptr) {
      on_change_();
      read_ints(snapshot);
      return *p;
    }
    return 0;
  }

  // the failing path reads the copy without a callback before it
  int snapshot_read_on_failing_path_without_callback_bad(int* p) {
    auto snapshot = entries_;
    if (p == nullptr) {
      read_ints(snapshot);
      return *p;
    }
    return 0;
  }
};

} // namespace latent_stop
