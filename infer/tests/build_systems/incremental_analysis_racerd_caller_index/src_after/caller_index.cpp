/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>
#include <thread>

class Counter {
 public:
  void start() {
    std::thread worker([this] {
      std::lock_guard<std::mutex> lock(mutex_);
      value_ = helper();
    });
    worker.detach();
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 protected:
  int helper() { return value_; }

  int probe() { return 1; }

 private:
  std::mutex mutex_;
  int value_ = 0;

  friend int peek(Counter& counter);
};

// calls the helper without the lock: the helper's race is reported
int peek(Counter& counter) { return counter.helper() + counter.probe(); }
