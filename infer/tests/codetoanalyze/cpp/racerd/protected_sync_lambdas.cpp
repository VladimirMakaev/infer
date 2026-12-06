/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <functional>
#include <mutex>
#include <vector>

// A protected helper is credited with its callers' lock when the methods of the class that call
// it hold the lock. Here it is also called from a lambda that runs synchronously while the same
// lock is held, so no call of the helper is unprotected. The lambda's own body is analysed
// without its invoker's lock: counting the lambda as an unlocked caller would report the helper.
namespace protected_sync_lambdas {

// The lambda runs inside std::for_each, under the guard.
class ForEachUnderLock {
 public:
  void set(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    helper_ok(x);
  }

  void set_all(const std::vector<int>& values) {
    std::lock_guard<std::mutex> lock(mutex_);
    std::for_each(values.begin(), values.end(), [this](int x) { helper_ok(x); });
  }

 protected:
  void helper_ok(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// A wrapper takes the lock and runs the lambda.
class WithLock {
 public:
  void set(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    helper_ok(x);
  }

  void update(int x) {
    with_lock([this, x] { helper_ok(x); });
  }

 protected:
  void helper_ok(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  template <class F>
  void with_lock(F&& f) {
    std::lock_guard<std::mutex> lock(mutex_);
    f();
  }

  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// A local lambda called inside the guard's scope.
class InvokedUnderLock {
 public:
  void set(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    helper_ok(x);
  }

  void update(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    auto apply = [this, x] { helper_ok(x); };
    apply();
  }

 protected:
  void helper_ok(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// A std::function built before the guard and called under it.
class StdFunctionUnderLock {
 public:
  void set(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    helper_ok(x);
  }

  void update(int x) {
    std::function<void()> apply = [this, x] { helper_ok(x); };
    std::lock_guard<std::mutex> lock(mutex_);
    apply();
  }

 protected:
  void helper_ok(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// Control: the wrapper's class with one more caller that takes no lock, which is reported on
// that caller and on the helper.
class WithLockAndUnlockedCaller {
 public:
  void set(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    helper_bad(x);
  }

  void update(int x) {
    with_lock([this, x] { helper_bad(x); });
  }

  void set_unlocked_bad(int x) { helper_bad(x); }

 protected:
  void helper_bad(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  template <class F>
  void with_lock(F&& f) {
    std::lock_guard<std::mutex> lock(mutex_);
    f();
  }

  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

} // namespace protected_sync_lambdas
