/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>

// The value of a pointer to member function is unknown to RacerD, as any other
// value it cannot name: copying one into a member is a write like any other.
namespace member_function_pointer {

struct Callback {
  int a() { return 1; }
  int b() { return 2; }
};

using Member = int (Callback::*)();
using Free = int (*)();

int free_b() { return 2; }

class CallbackSlot {
  std::mutex mutex_;
  Member copied_ = nullptr;
  Member direct_ = nullptr;
  Free free_copied_ = nullptr;
  Free free_direct_ = nullptr;

 public:
  void reset_ok() {
    std::lock_guard<std::mutex> lock(mutex_);
    Member member = &Callback::b;
    copied_ = member;
    direct_ = &Callback::b;
    Free fn = &free_b;
    free_copied_ = fn;
    free_direct_ = &free_b;
  }

  Member read_copied_member_bad() { return copied_; }

  Member read_direct_member_bad() { return direct_; }

  Member read_copied_member_locked_ok() {
    std::lock_guard<std::mutex> lock(mutex_);
    return copied_;
  }

  // the address of a function is a constant, so RacerD does not count the
  // locked write of a copy of it
  Free FN_read_copied_free_bad() { return free_copied_; }

  Free read_direct_free_bad() { return free_direct_; }
};

} // namespace member_function_pointer
