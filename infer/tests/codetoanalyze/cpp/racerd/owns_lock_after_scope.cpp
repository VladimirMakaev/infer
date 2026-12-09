/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>
#include <thread>

// A condition-variable wait checks the guard's owns_lock(), which is read as a try-lock: on the
// successful branch the lock count goes up once more, so it is still positive after the guard's
// scope has closed and the lock has been released. A protected helper is credited with its
// callers' lock only when the callers are methods of the class, and a lambda is not one, so a
// helper called from a lambda after that scope keeps its unprotected read and it is reported.
// The same rule is why the helper called inside the guard's scope is reported too (FP_).
namespace owns_lock_after_scope {

[[noreturn]] void die();

// Stands for a condition-variable wait: it receives the guard and checks that the guard owns its
// lock, as libc++'s waits do.
inline void wait_like(std::unique_lock<std::mutex>& lock) {
  if (!lock.owns_lock()) {
    die();
  }
}

class AfterWaitScope {
 public:
  void start() {
    thread_ = std::thread([this]() {
      while (true) {
        {
          std::unique_lock<std::mutex> lock(mutex_);
          wait_like(lock);
        }
        if (read_after_wait_scope_bad()) {
          return;
        }
      }
    });
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool read_after_wait_scope_bad() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
  std::thread thread_;
};

// Control: the same loop without the wait is reported, on the helper and on the thread's lambda.
class AfterScope {
 public:
  void start() {
    thread_ = std::thread([this]() {
      while (true) {
        {
          std::unique_lock<std::mutex> lock(mutex_);
          (void)0;
        }
        if (read_after_scope_bad()) {
          return;
        }
      }
    });
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool read_after_scope_bad() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
  std::thread thread_;
};

// Known false positive: the helper is called while the guard still holds the lock, after the
// wait. Its only caller is the lambda, which does not count as a caller, so the helper is never
// credited with the lock and its read is reported.
class InsideWaitScope {
 public:
  void start() {
    thread_ = std::thread([this]() {
      while (true) {
        std::unique_lock<std::mutex> lock(mutex_);
        wait_like(lock);
        if (FP_read_inside_wait_scope_ok()) {
          return;
        }
      }
    });
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool FP_read_inside_wait_scope_ok() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
  std::thread thread_;
};

} // namespace owns_lock_after_scope
