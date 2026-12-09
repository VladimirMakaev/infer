/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>
#include <thread>

// A protected helper is credited with its callers' lock when the methods of the class that call
// it hold the lock. A lambda is not one of those methods, so an unlocked call from a lambda does
// not stop the credit.
namespace protected_lambda_callers {

// The thread's lambda calls the helper unlocked, racing with set(), and is reported at the call.
// Known false negative: the only method calling the helper holds the lock, so the helper is not.
class LambdaCallerUnlocked {
 public:
  void start() {
    thread_ = std::thread([this]() { sink(FN_read_helper_bad()); });
  }

  void stop() { thread_.join(); }

  bool read_locked_ok() {
    std::lock_guard<std::mutex> lock(mutex_);
    return FN_read_helper_bad();
  }

  void set(bool ready) {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = ready;
  }

 protected:
  bool FN_read_helper_bad() { return ready_; }

 private:
  static void sink(bool);
  bool ready_ = false;
  std::mutex mutex_;
  std::thread thread_;
};

// Control: the same unlocked call from a method of the class is reported, on the caller and on
// the helper.
class MethodCallerUnlocked {
 public:
  bool read_unlocked_bad() { return read_helper_bad(); }

  bool read_locked_ok() {
    std::lock_guard<std::mutex> lock(mutex_);
    return read_helper_bad();
  }

  void set(bool ready) {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = ready;
  }

 protected:
  bool read_helper_bad() { return ready_; }

 private:
  bool ready_ = false;
  std::mutex mutex_;
};

} // namespace protected_lambda_callers
