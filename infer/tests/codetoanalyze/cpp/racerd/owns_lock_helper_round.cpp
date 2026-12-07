/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>

// A protected helper is credited with its callers' lock when every caller in the class holds it.
// Each class below calls the helper after an owns_lock() test of a guard on another mutex, and in
// each one the data mutex is really held at the call, so the helper's read must stay silent. The
// last class holds the controls: real races that must stay reported, and one race read after both
// locks are gone.
namespace owns_lock_helper_round {

// The data mutex is held by the caller of middle(), which tests and destroys its own guard first.
class InheritedLock final {
 public:
  int read_ok() {
    std::lock_guard<std::mutex> lock(data_mu_);
    return middle();
  }

  void write(int value) {
    std::lock_guard<std::mutex> lock(data_mu_);
    value_ = value;
  }

 protected:
  int middle() {
    {
      std::unique_lock<std::mutex> scoped(aux_mu_);
      if (!scoped.owns_lock())
        return 0;
    }
    return helper_ok();
  }

  int helper_ok() { return value_; }

 private:
  std::mutex data_mu_;
  std::mutex aux_mu_;
  int value_ = 0;
};

// The data mutex is taken by the override that read_with() reaches through a virtual call.
class Policy {
 public:
  virtual void enter() {}
  virtual void leave() {}
};

class LockingPolicy final : public Policy {
 public:
  explicit LockingPolicy(std::mutex& mutex) : mutex_(mutex) {}
  void enter() override { mutex_.lock(); }
  void leave() override { mutex_.unlock(); }

 private:
  std::mutex& mutex_;
};

class VirtualLock final {
 public:
  int read_ok() {
    LockingPolicy locking(data_mu_);
    return read_with(locking);
  }

  void write(int value) {
    std::lock_guard<std::mutex> lock(data_mu_);
    value_ = value;
  }

 protected:
  int helper_ok() { return value_; }

 private:
  int read_with(Policy& policy) {
    {
      std::unique_lock<std::mutex> scoped(aux_mu_);
      if (!scoped.owns_lock())
        return 0;
    }
    policy.enter();
    int value = helper_ok();
    policy.leave();
    return value;
  }

  std::mutex data_mu_;
  std::mutex aux_mu_;
  int value_ = 0;
};

// The data mutex is taken in take() and stays held after it returns; an empty guard is destroyed
// on the way out.
class SummaryLock final {
 public:
  int read_ok() {
    {
      std::unique_lock<std::mutex> scoped(aux_mu_);
      if (!scoped.owns_lock())
        return 0;
    }
    take();
    int value = helper_ok();
    data_mu_.unlock();
    return value;
  }

  void write(int value) {
    std::lock_guard<std::mutex> lock(data_mu_);
    value_ = value;
  }

 protected:
  int helper_ok() { return value_; }

 private:
  void take() {
    data_mu_.lock();
    std::unique_lock<std::mutex> empty;
  }

  std::mutex data_mu_;
  std::mutex aux_mu_;
  int value_ = 0;
};

// true_positive_bad and unguarded_bad read without the lock. after_query_bad is read after both the
// scoped_lock and the tested guard are gone, so it races with write(): its race is missed today,
// because the owns_lock() test is counted as a second acquisition that outlives the guard.
class Controls {
 public:
  int acquired_here_ok() {
    std::scoped_lock lock(data_mu_, other_mu_);
    {
      std::unique_lock<std::mutex> queried(query_mu_);
      if (!queried.owns_lock())
        return 0;
    }
    return inside_ok();
  }

  int released_bad() {
    {
      std::scoped_lock lock(data_mu_, other_mu_);
      std::unique_lock<std::mutex> queried(query_mu_);
      if (!queried.owns_lock())
        return 0;
    }
    return after_query_bad();
  }

  int true_positive_bad() { return unguarded_bad(); }

  void write(int value) {
    std::lock_guard<std::mutex> lock(data_mu_);
    safe_ = value;
    unsafe_ = value;
    unguarded_ = value;
  }

 protected:
  int inside_ok() { return safe_; }
  int after_query_bad() { return unsafe_; }
  int unguarded_bad() { return unguarded_; }

 private:
  std::mutex data_mu_;
  std::mutex other_mu_;
  std::mutex query_mu_;
  int safe_ = 0;
  int unsafe_ = 0;
  int unguarded_ = 0;
};

} // namespace owns_lock_helper_round
