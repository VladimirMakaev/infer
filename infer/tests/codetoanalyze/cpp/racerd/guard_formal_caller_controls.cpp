/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Guard entry requirements must also protect the helper's caller-site evidence.
namespace std {
struct __attribute__((capability("mutex"))) mutex { void lock(); void unlock(); };
template<class M> struct unique_lock {
  unique_lock();
  explicit unique_lock(M&);
  ~unique_lock();
};
}

class GuardFormalHelperCounter {
  std::mutex mutex_;
  int value_ = 0;
 protected:
  int leaf_ok() { return value_; }
 public:
  void write_ok(int value) { std::unique_lock<std::mutex> held(mutex_); value_ = value; }
  int guarded_read_ok(std::unique_lock<std::mutex>& held) { return leaf_ok(); }
  int locked_caller_ok() {
    std::unique_lock<std::mutex> held(mutex_);
    return guarded_read_ok(held);
  }
  int empty_guard_caller_bad() {
    std::unique_lock<std::mutex> empty;
    return guarded_read_ok(empty);
  }
};
