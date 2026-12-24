/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Known false positive. A helper takes the caller's guard as an optional and
// locks the mutex itself only when no guard is passed. A caller that holds the
// lock passes its guard, so the mutex is taken once, but the helper's
// acquisition is applied to the caller on every path and a self deadlock is
// reported. The FP_ row disappears when the helper's acquisition is tied to
// the empty optional; the _bad control, which holds the lock and passes no
// guard, must keep reporting. It has a class of its own because only one self
// deadlock on the same lock is reported per class.

#include <functional>
#include <mutex>
#include <optional>

namespace optional_held_lock {

using HeldLock =
    std::optional<std::reference_wrapper<std::unique_lock<std::mutex>>>;

class PassesGuard {
 public:
  int FP_set_passing_held_lock_ok() {
    std::unique_lock<std::mutex> lock(mutex_);
    set_value(1, std::ref(lock));
    return value_;
  }

  void set_without_lock_ok() { set_value(2, std::nullopt); }

 private:
  void set_value(int v, HeldLock held) {
    if (!held.has_value()) {
      std::lock_guard<std::mutex> guard(mutex_);
      value_ = v;
      return;
    }
    value_ = v;
  }

  std::mutex mutex_;
  int value_ = 0;
};

class DropsGuard {
 public:
  int set_holding_lock_without_passing_it_bad() {
    std::unique_lock<std::mutex> lock(mutex_);
    set_value(3, std::nullopt);
    return value_;
  }

 private:
  void set_value(int v, HeldLock held) {
    if (!held.has_value()) {
      std::lock_guard<std::mutex> guard(mutex_);
      value_ = v;
      return;
    }
    value_ = v;
  }

  std::mutex mutex_;
  int value_ = 0;
};

} // namespace optional_held_lock
