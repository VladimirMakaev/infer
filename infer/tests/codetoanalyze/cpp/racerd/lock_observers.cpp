/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Header-free API declarations keep the observer check independent of library versions.
namespace std {
struct mutex {
  void lock();
  void unlock();
  bool try_lock();
};
struct shared_mutex {
  void lock();
  void unlock();
  void lock_shared();
  void unlock_shared();
};
struct defer_lock_t {};
extern const defer_lock_t defer_lock;
struct try_to_lock_t {};
extern const try_to_lock_t try_to_lock;
struct adopt_lock_t {};
extern const adopt_lock_t adopt_lock;
template <class Mutex> struct unique_lock {
  unique_lock();
  explicit unique_lock(Mutex&);
  unique_lock(Mutex&, defer_lock_t);
  unique_lock(Mutex&, try_to_lock_t);
  unique_lock(Mutex&, adopt_lock_t);
  unique_lock(unique_lock&&);
  unique_lock& operator=(unique_lock&&);
  ~unique_lock();
  void lock();
  void unlock();
  bool try_lock();
  bool owns_lock() const;
  explicit operator bool() const { return owns_lock(); }
};
template <class Mutex> struct shared_lock {
  explicit shared_lock(Mutex&);
  shared_lock(Mutex&, try_to_lock_t);
  ~shared_lock();
  bool owns_lock() const;
  explicit operator bool() const { return owns_lock(); }
};
template <class Mutex> struct lock_guard {
  explicit lock_guard(Mutex&);
  ~lock_guard();
};
struct thread {
  thread() = default;
  template <class F> explicit thread(F) {}
};
}

[[noreturn]] void observer_check_failed();
void observer_wait_unavailable();

namespace std {
struct condition_variable {
  void wait(unique_lock<mutex>& guard) {
    if (!guard.owns_lock()) {
      observer_check_failed();
    }
    observer_wait_unavailable();
  }
};
}

namespace lock_observers {

// not std::move: another fixture of this directory defines that one
template <class T> T&& move(T& value) { return static_cast<T&&>(value); }

class Worker {
 public:
  void start() {
    thread_ = std::thread([this] {
      while (true) {
        {
          std::unique_lock<std::mutex> guard(mutex_);
          condition_.wait(guard);
        }
        if (snapshot_bad()) {
          return;
        }
      }
    });
  }
  void set_ok() {
    std::lock_guard<std::mutex> guard(mutex_);
    flag_ = true;
  }

 protected:
  bool snapshot_bad() { return flag_; }

 private:
  std::mutex mutex_;
  std::condition_variable condition_;
  bool flag_ = false;
  std::thread thread_;
};

class ControlWorker {
 public:
  void start() {
    thread_ = std::thread([this] {
      while (true) {
        {
          std::unique_lock<std::mutex> guard(mutex_);
          (void)guard;
        }
        if (snapshot_bad()) {
          return;
        }
      }
    });
  }
  void set_ok() {
    std::lock_guard<std::mutex> guard(mutex_);
    flag_ = true;
  }

 protected:
  bool snapshot_bad() { return flag_; }

 private:
  std::mutex mutex_;
  bool flag_ = false;
  std::thread thread_;
};

class Counter {
 public:
  void set_ok(int value) {
    std::lock_guard<std::mutex> guard(mutex_);
    value_ = value;
  }

  void set_shared_ok(int value) {
    std::unique_lock<std::shared_mutex> guard(shared_mutex_);
    shared_value_ = value;
  }

  int owns_inside_ok() {
    std::unique_lock<std::mutex> guard(mutex_);
    return guard.owns_lock() ? value_ : 0;
  }

  int bool_inside_ok() {
    std::unique_lock<std::mutex> guard(mutex_);
    return guard ? value_ : 0;
  }

  int repeated_query_after_scope_bad() {
    {
      std::unique_lock<std::mutex> guard(mutex_);
      if (!guard.owns_lock() || !guard.owns_lock()) {
        observer_check_failed();
      }
    }
    return value_;
  }

  int bool_after_scope_bad() {
    {
      std::unique_lock<std::mutex> guard(mutex_);
      if (!guard) {
        observer_check_failed();
      }
    }
    return value_;
  }

  int query_then_unlock_bad() {
    std::unique_lock<std::mutex> guard(mutex_);
    bool owned = guard.owns_lock();
    guard.unlock();
    return owned ? value_ : 0;
  }

  int false_query_preserves_other_lock_ok() {
    std::unique_lock<std::mutex> guard(mutex_);
    std::unique_lock<std::mutex> deferred(other_mutex_, std::defer_lock);
    return !deferred.owns_lock() ? value_ : 0;
  }

  int cv_wait_then_unlocked_bad() {
    {
      std::unique_lock<std::mutex> guard(mutex_);
      condition_.wait(guard);
    }
    return value_;
  }

  int cv_wait_then_locked_ok() {
    std::unique_lock<std::mutex> guard(mutex_);
    condition_.wait(guard);
    return value_;
  }

  int shared_query_after_scope_bad() {
    {
      std::shared_lock<std::shared_mutex> guard(shared_mutex_);
      if (!guard.owns_lock()) {
        observer_check_failed();
      }
    }
    return shared_value_;
  }

  int shared_bool_after_scope_bad() {
    {
      std::shared_lock<std::shared_mutex> guard(shared_mutex_);
      if (!guard) {
        observer_check_failed();
      }
    }
    return shared_value_;
  }

  int guard_try_lock_true_ok() {
    std::unique_lock<std::mutex> guard(mutex_, std::defer_lock);
    return guard.try_lock() ? value_ : 0;
  }

  int try_to_lock_owns_ok() {
    std::unique_lock<std::mutex> guard(mutex_, std::try_to_lock);
    return guard.owns_lock() ? value_ : 0;
  }

  void try_to_lock_owns_write_ok(int value) {
    std::unique_lock<std::mutex> guard(mutex_, std::try_to_lock);
    if (guard.owns_lock()) {
      value_ = value;
    }
  }

  int try_to_lock_bool_ok() {
    std::unique_lock<std::mutex> guard(mutex_, std::try_to_lock);
    return guard ? value_ : 0;
  }

  int try_to_lock_owns_false_bad() {
    std::unique_lock<std::mutex> guard(mutex_, std::try_to_lock);
    return !guard.owns_lock() ? value_ : 0;
  }

  int try_to_lock_bool_false_bad() {
    std::unique_lock<std::mutex> guard(mutex_, std::try_to_lock);
    return !guard ? value_ : 0;
  }

  int shared_try_to_lock_owns_ok() {
    std::shared_lock<std::shared_mutex> guard(shared_mutex_, std::try_to_lock);
    if (!guard.owns_lock()) {
      return 0;
    }
    return shared_value_;
  }

  int shared_try_to_lock_bool_ok() {
    std::shared_lock<std::shared_mutex> guard(shared_mutex_, std::try_to_lock);
    return guard ? shared_value_ : 0;
  }

  int shared_try_to_lock_owns_false_bad() {
    std::shared_lock<std::shared_mutex> guard(shared_mutex_, std::try_to_lock);
    return !guard.owns_lock() ? shared_value_ : 0;
  }

  int try_to_lock_query_helper_ok() {
    std::unique_lock<std::mutex> guard(mutex_, std::try_to_lock);
    require_owned(guard);
    return value_;
  }

  int outer_lock_survives_queried_guard_helper_ok() {
    std::unique_lock<std::mutex> guard(mutex_);
    queried_guard_scope();
    return value_;
  }

  int defer_then_lock_ok() {
    std::unique_lock<std::mutex> guard(mutex_, std::defer_lock);
    guard.lock();
    return guard.owns_lock() ? value_ : 0;
  }

  int defer_then_lock_after_scope_bad() {
    {
      std::unique_lock<std::mutex> guard(mutex_, std::defer_lock);
      guard.lock();
      require_owned(guard);
    }
    return value_;
  }

  int adopt_held_lock_ok() {
    mutex_.lock();
    std::unique_lock<std::mutex> guard(mutex_, std::adopt_lock);
    return guard.owns_lock() ? value_ : 0;
  }

  int adopt_after_scope_bad() {
    mutex_.lock();
    {
      std::unique_lock<std::mutex> guard(mutex_, std::adopt_lock);
      require_owned(guard);
    }
    return value_;
  }

  int move_held_guard_ok() {
    std::unique_lock<std::mutex> source(mutex_);
    std::unique_lock<std::mutex> target(move(source));
    return target.owns_lock() ? value_ : 0;
  }

  int moved_from_destroyed_ok() {
    std::unique_lock<std::mutex> target;
    {
      std::unique_lock<std::mutex> source(mutex_);
      target = move(source);
    }
    return target.owns_lock() ? value_ : 0;
  }

  int move_after_scope_bad() {
    {
      std::unique_lock<std::mutex> source(mutex_);
      std::unique_lock<std::mutex> target(move(source));
      require_owned(target);
    }
    return value_;
  }

  int two_guards_release_one_ok() {
    std::unique_lock<std::mutex> first(mutex_);
    std::unique_lock<std::shared_mutex> second(shared_mutex_);
    second.unlock();
    return first.owns_lock() ? value_ : 0;
  }

  int two_guards_after_scope_bad() {
    {
      std::unique_lock<std::mutex> first(mutex_);
      std::unique_lock<std::shared_mutex> second(shared_mutex_);
      require_owned(first);
      (void)second.owns_lock();
    }
    return value_;
  }

  int callee_unlocks_guard_bad() {
    std::unique_lock<std::mutex> guard(mutex_);
    unlock_guard(guard);
    return value_;
  }

  int forwarded_query_ok() {
    std::unique_lock<std::mutex> guard(mutex_, std::try_to_lock);
    return query_guard(guard) ? value_ : 0;
  }

  int guard_try_lock_false_bad() {
    std::unique_lock<std::mutex> guard(mutex_, std::defer_lock);
    return !guard.try_lock() ? value_ : 0;
  }

  int mutex_try_lock_true_ok() {
    if (mutex_.try_lock()) {
      int value = value_;
      mutex_.unlock();
      return value;
    }
    return 0;
  }

  int mutex_try_lock_false_bad() {
    return !mutex_.try_lock() ? value_ : 0;
  }

 private:
  static bool query_guard(std::unique_lock<std::mutex>& guard) { return guard.owns_lock(); }

  static void unlock_guard(std::unique_lock<std::mutex>& guard) { guard.unlock(); }

  static void require_owned(std::unique_lock<std::mutex>& guard) {
    if (!guard.owns_lock()) {
      observer_check_failed();
    }
  }

  void queried_guard_scope() {
    std::unique_lock<std::mutex> guard(other_mutex_, std::try_to_lock);
    require_owned(guard);
  }

  std::mutex mutex_;
  std::mutex other_mutex_;
  std::shared_mutex shared_mutex_;
  std::condition_variable condition_;
  int value_ = 0;
  int shared_value_ = 0;
};

} // namespace lock_observers
