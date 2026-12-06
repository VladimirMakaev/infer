/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <chrono>
#include <condition_variable>
#include <mutex>
#include <thread>

// A condition variable wait releases its lock while blocked and owns it again when it returns: a
// read after the wait inside the guard's scope is protected, a read after the guard's scope is
// not. Each wait form below has one of each, read through a protected helper.
namespace condition_variable_wait_after_scope {

class MethodCallers {
 public:
  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    a_ = b_ = c_ = d_ = e_ = f_ = g_ = h_ = value;
    ready_ = true;
  }

  int wait_pred_then_read_bad() {
    {
      std::unique_lock<std::mutex> lock(mutex_);
      cv_.wait(lock, [this] { return ready_; });
    }
    return wait_pred_helper_after_scope_bad();
  }

  int wait_pred_and_read_ok() {
    std::unique_lock<std::mutex> lock(mutex_);
    cv_.wait(lock, [this] { return ready_; });
    return wait_pred_helper_inside_scope_ok();
  }

  int wait_for_then_read_bad() {
    {
      std::unique_lock<std::mutex> lock(mutex_);
      cv_.wait_for(lock, std::chrono::milliseconds(5));
    }
    return wait_for_helper_after_scope_bad();
  }

  int wait_for_and_read_ok() {
    std::unique_lock<std::mutex> lock(mutex_);
    cv_.wait_for(lock, std::chrono::milliseconds(5));
    return wait_for_helper_inside_scope_ok();
  }

  int wait_for_pred_then_read_bad() {
    {
      std::unique_lock<std::mutex> lock(mutex_);
      cv_.wait_for(lock, std::chrono::seconds(1), [this] { return ready_; });
    }
    return wait_for_pred_helper_after_scope_bad();
  }

  int wait_for_pred_and_read_ok() {
    std::unique_lock<std::mutex> lock(mutex_);
    cv_.wait_for(lock, std::chrono::seconds(1), [this] { return ready_; });
    return wait_for_pred_helper_inside_scope_ok();
  }

  int wait_until_then_read_bad() {
    {
      std::unique_lock<std::mutex> lock(mutex_);
      cv_.wait_until(lock,
                     std::chrono::steady_clock::now() + std::chrono::milliseconds(5));
    }
    return wait_until_helper_after_scope_bad();
  }

  int wait_until_and_read_ok() {
    std::unique_lock<std::mutex> lock(mutex_);
    cv_.wait_until(lock,
                   std::chrono::steady_clock::now() + std::chrono::milliseconds(5));
    return wait_until_helper_inside_scope_ok();
  }

 protected:
  int wait_pred_helper_after_scope_bad() { return a_; }
  int wait_pred_helper_inside_scope_ok() { return b_; }
  int wait_for_helper_after_scope_bad() { return c_; }
  int wait_for_helper_inside_scope_ok() { return d_; }
  int wait_for_pred_helper_after_scope_bad() { return e_; }
  int wait_for_pred_helper_inside_scope_ok() { return f_; }
  int wait_until_helper_after_scope_bad() { return g_; }
  int wait_until_helper_inside_scope_ok() { return h_; }

 private:
  std::mutex mutex_;
  std::condition_variable cv_;
  bool ready_ = false;
  int a_ = 0, b_ = 0, c_ = 0, d_ = 0, e_ = 0, f_ = 0, g_ = 0, h_ = 0;
};

// The same from a thread's lambda. The inside helper is also called by a locked method, so that it
// is protected whichever callers of a helper are counted.
class LambdaCaller {
 public:
  void start() {
    thread_ = std::thread([this] {
      {
        std::unique_lock<std::mutex> lock(mutex_);
        cv_.wait_for(lock, std::chrono::seconds(1), [this] { return ready_; });
        (void)lambda_helper_inside_scope_ok();
      }
      (void)lambda_helper_after_scope_bad();
    });
  }

  void stop() { thread_.join(); }

  int read_locked_ok() {
    std::lock_guard<std::mutex> lock(mutex_);
    return lambda_helper_inside_scope_ok();
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    after_ = inside_ = value;
    ready_ = true;
  }

 protected:
  int lambda_helper_after_scope_bad() { return after_; }
  int lambda_helper_inside_scope_ok() { return inside_; }

 private:
  std::mutex mutex_;
  std::condition_variable cv_;
  bool ready_ = false;
  int after_ = 0, inside_ = 0;
  std::thread thread_;
};

// Direct reads, no helper.
class DirectReads {
 public:
  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    after_ = inside_ = value;
  }

  int read_after_wait_for_scope_bad() {
    {
      std::unique_lock<std::mutex> lock(mutex_);
      cv_.wait_for(lock, std::chrono::milliseconds(5));
    }
    return after_;
  }

  int read_inside_wait_for_scope_ok() {
    std::unique_lock<std::mutex> lock(mutex_);
    cv_.wait_for(lock, std::chrono::milliseconds(5));
    return inside_;
  }

 private:
  std::mutex mutex_;
  std::condition_variable cv_;
  int after_ = 0, inside_ = 0;
};

} // namespace condition_variable_wait_after_scope
