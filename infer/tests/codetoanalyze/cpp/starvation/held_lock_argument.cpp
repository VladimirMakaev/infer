/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A helper told by a pointer or an integer argument whether its caller already
// holds the lock. Such arguments do not decide whether the helper's lock is
// applied to the caller: the address of a variable can be null, and a small
// literal can become zero when converted to the parameter type. Each class has
// its own mutex because only one self deadlock on the same lock is reported
// per class.

#include <mutex>

namespace held_lock_argument {

// Known false positive: a pointer to the held guard is not taken as the guard.
class PassesGuardPointer {
 public:
  void FP_set_passing_held_lock_ok() {
    std::unique_lock<std::mutex> lock(mutex_);
    set_value(1, &lock);
  }

 private:
  void set_value(int v, std::unique_lock<std::mutex>* held) {
    if (held == nullptr) {
      std::lock_guard<std::mutex> guard(mutex_);
      value_ = v;
      return;
    }
    value_ = v;
  }

  std::mutex mutex_;
  int value_ = 0;
};

// the address of an undefined weak symbol is null
extern int weak_object __attribute__((weak));

class PassesWeakAddress {
 public:
  void set_passing_weak_address_bad() {
    std::lock_guard<std::mutex> lock(mutex_);
    set_value(&weak_object);
  }

 private:
  void set_value(int* held) {
    if (!held) {
      std::lock_guard<std::mutex> guard(mutex_);
    }
  }

  std::mutex mutex_;
};

// 4 converts to 0 as a two-bit signed integer
class PassesNarrowedFlag {
 public:
  void set_passing_narrowed_flag_bad() {
    std::lock_guard<std::mutex> lock(mutex_);
    set_value(4);
  }

 private:
  void set_value(_BitInt(2) locked) {
    if (!locked) {
      std::lock_guard<std::mutex> guard(mutex_);
    }
  }

  std::mutex mutex_;
};

} // namespace held_lock_argument
