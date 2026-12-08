/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>
#include <thread>

// A protected helper is credited with its callers' lock when every call recorded for it holds the
// lock: calls from lambdas, private methods and other files count. A caller that tests whether a
// guard holds its lock, directly or in a callee, never gives credit: the test is counted as one more
// acquisition, so the lock it seems to hold may be gone.
namespace protected_recorded_callers {

[[noreturn]] void die();

inline void wait_like(std::unique_lock<std::mutex>& lock) {
  if (!lock.owns_lock()) {
    die();
  }
}

// The helper's only call is in a lambda that holds the lock.
class LambdaOnlyLocked {
 public:
  void start() {
    std::thread worker([this] {
      std::lock_guard<std::mutex> lock(mutex_);
      value_ = helper_ok();
    });
    worker.detach();
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 protected:
  int helper_ok() { return value_; }

 private:
  std::mutex mutex_;
  int value_ = 0;
};

// The lambda calls the helper after a tested guard's scope: the lock is gone.
class ObservedLambda {
 public:
  void start() {
    std::thread worker([this] {
      {
        std::unique_lock<std::mutex> lock(mutex_);
        wait_like(lock);
      }
      value_ = helper_bad();
    });
    worker.detach();
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 protected:
  int helper_bad() { return value_; }

 private:
  std::mutex mutex_;
  int value_ = 0;
};

// The same, with the tested guard's scope inside a callee of the lambda.
class ObservedThroughCallee {
 public:
  void start() {
    std::thread worker([this] {
      poll();
      value_ = helper_bad();
    });
    worker.detach();
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 protected:
  int helper_bad() { return value_; }

 private:
  void poll() {
    std::unique_lock<std::mutex> lock(mutex_);
    wait_like(lock);
  }

  std::mutex mutex_;
  int value_ = 0;
};

// The helper's only caller is a private method, called with the lock held.
class PrivateIntermediary {
 public:
  int read() {
    std::lock_guard<std::mutex> lock(mutex_);
    return middle();
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 protected:
  int helper_ok() { return value_; }

 private:
  int middle() { return helper_ok(); }

  std::mutex mutex_;
  int value_ = 0;
};

// Known false negative: the protected caller tests its guard, leaves the scope and then calls the
// helper, so the helper races with set(). The test is counted as one more acquisition, the call
// looks locked, and the protected caller's site credits the helper.
class V3Mirror {
 public:
  int read_unlocked() { return middle(); }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 protected:
  int middle() {
    {
      std::unique_lock<std::mutex> scoped(aux_mutex_);
      if (!scoped.owns_lock()) {
        return 0;
      }
    }
    return FN_helper_bad();
  }

  int FN_helper_bad() { return value_; }

 private:
  std::mutex mutex_, aux_mutex_;
  int value_ = 0;
};

} // namespace protected_recorded_callers
