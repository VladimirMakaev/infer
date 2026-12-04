/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>
#include <thread>

// Known false negative. A condition-variable wait checks the guard's owns_lock(), which is read
// as a try-lock: on the successful branch the lock count goes up once more, so it is still
// positive after the guard's scope has closed and the lock has been released. A protected helper
// called after that scope is then credited with the lock, and its unprotected read racing with
// the write under the mutex is not reported. The FN_ row appears when the count stops treating
// owns_lock() as an acquisition; the _bad control without the wait is reported today.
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
        if (FN_read_after_wait_scope_bad()) {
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
  bool FN_read_after_wait_scope_bad() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
  std::thread thread_;
};

// Control: the same loop without the wait is reported.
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

// Control: the helper is called while the guard still holds the lock, after the wait.
class InsideWaitScope {
 public:
  void start() {
    thread_ = std::thread([this]() {
      while (true) {
        std::unique_lock<std::mutex> lock(mutex_);
        wait_like(lock);
        if (read_inside_wait_scope_ok()) {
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
  bool read_inside_wait_scope_ok() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
  std::thread thread_;
};

} // namespace owns_lock_after_scope
