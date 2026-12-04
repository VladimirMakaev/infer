/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace std {
struct __attribute__((capability("mutex"))) mutex {
  void lock();
  void unlock();
};
template <class M> struct unique_lock {
  unique_lock();
  explicit unique_lock(M&);
  ~unique_lock();
  void unlock();
};
}

class ConditionalGuardCounter {
  std::mutex mutex_;
  int value_ = 0;

 public:
  void write_ok(int value) {
    std::unique_lock<std::mutex> held(mutex_);
    value_ = value;
  }

  int untouched_guard_read_ok(std::unique_lock<std::mutex>& held) {
    return value_;
  }

  int always_unlock_then_read_bad(std::unique_lock<std::mutex>& held) {
    held.unlock();
    return value_;
  }

  int conditional_unlock_then_read_bad(std::unique_lock<std::mutex>& held, bool release) {
    if (release) {
      held.unlock();
    }
    return value_;
  }
};
