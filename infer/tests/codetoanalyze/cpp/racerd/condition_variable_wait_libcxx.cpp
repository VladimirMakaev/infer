/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Library headers are not translated in tests, so this file mirrors how libc++
// implements the waits of std::condition_variable and
// std::condition_variable_any, with their bodies visible as they are in a
// preprocessed translation unit: wait_for and wait_until reach
// __do_timed_wait, which first tests lk.owns_lock(), wait_until calls the
// clock's now() before and after it blocks, and condition_variable_any's wait
// calls the lock's own unlock() and lock(). Do not include C++ standard
// headers: <mutex> pulls in the real <condition_variable>.
namespace condition_variable_wait_libcxx {
class Handle;
} // namespace condition_variable_wait_libcxx

namespace std {
inline namespace __1 {

template <long long N, long long D = 1>
struct ratio {};

namespace chrono {

template <class Rep, class Period = ratio<1>>
struct duration {
  Rep rep_;
  Rep count() const { return rep_; }
};

template <class Clock, class Duration = typename Clock::duration>
struct time_point {
  Duration d_;
  Duration time_since_epoch() const { return d_; }
};

struct steady_clock {
  using duration = chrono::duration<long long, ratio<1, 1000>>;
  using time_point = chrono::time_point<steady_clock, duration>;
  static time_point now();
};

} // namespace chrono

struct mutex {
  void lock();
  void unlock();
};

template <class M>
struct unique_lock {
  explicit unique_lock(M& m);
  ~unique_lock();
  bool owns_lock() const;
};

[[noreturn]] void __throw_system_error(int ev, const char* what);

enum class cv_status { no_timeout, timeout };

class condition_variable {
 public:
  void notify_one();

  void wait(unique_lock<mutex>& lk);

  template <class Rep, class Period>
  cv_status wait_for(unique_lock<mutex>& lk,
                     const chrono::duration<Rep, Period>& d) {
    if (d.count() <= Rep(0)) {
      return cv_status::timeout;
    }
    __do_timed_wait(lk, chrono::steady_clock::now());
    return cv_status::no_timeout;
  }

  template <class Rep, class Period, class Predicate>
  bool wait_for(unique_lock<mutex>& lk,
                const chrono::duration<Rep, Period>& d,
                Predicate pred) {
    while (!pred()) {
      if (wait_for(lk, d) == cv_status::timeout) {
        return pred();
      }
    }
    return true;
  }

  template <class Clock, class Duration>
  cv_status wait_until(unique_lock<mutex>& lk,
                       const chrono::time_point<Clock, Duration>& t) {
    typename Clock::time_point now = Clock::now();
    if (t.time_since_epoch().count() <= now.time_since_epoch().count()) {
      return cv_status::timeout;
    }
    __do_timed_wait(lk, chrono::steady_clock::now());
    now = Clock::now();
    return now.time_since_epoch().count() < t.time_since_epoch().count()
               ? cv_status::no_timeout
               : cv_status::timeout;
  }

 private:
  void __do_timed_wait(unique_lock<mutex>& lk,
                       chrono::steady_clock::time_point tp) {
    if (!lk.owns_lock()) {
      __throw_system_error(1,
                           "condition_variable::timed wait: mutex not locked");
    }
    __clock_wait(lk, tp);
  }

  void __clock_wait(unique_lock<mutex>& lk,
                    chrono::steady_clock::time_point tp);
};

class condition_variable_any {
 public:
  template <class Lock>
  void wait(Lock& lock) {
    {
      unique_lock<mutex> internal(mut_);
      lock.unlock();
      cv_.wait(internal);
    }
    lock.lock();
  }

  // a wait declared with its own effect
  void wait(condition_variable_wait_libcxx::Handle& handle)
      __attribute__((release_capability(handle)));

 private:
  condition_variable cv_;
  mutex mut_;
};

} // namespace __1
} // namespace std

namespace condition_variable_wait_libcxx {

using millis = std::chrono::duration<int, std::ratio<1, 1000>>;

// A wait owns its lock again when it returns, and the lock is released when
// the guard's scope ends, so a read after the scope is unprotected.
class StandardClock {
 public:
  void write(int value) {
    std::unique_lock<std::mutex> lock(mutex_);
    after_for_ = inside_for_ = after_until_ = inside_until_ = polled_ = value;
    after_notify_ = inside_notify_ = unlocked_ = value;
  }

  int read_after_wait_for_scope_bad() {
    {
      std::unique_lock<std::mutex> lock(mutex_);
      cv_.wait_for(lock, millis{5});
    }
    return after_for_;
  }

  int read_inside_wait_for_scope_ok() {
    std::unique_lock<std::mutex> lock(mutex_);
    cv_.wait_for(lock, millis{5});
    return inside_for_;
  }

  int read_after_wait_until_scope_bad() {
    {
      std::unique_lock<std::mutex> lock(mutex_);
      cv_.wait_until(lock, std::chrono::steady_clock::now());
    }
    return after_until_;
  }

  int read_inside_wait_until_scope_ok() {
    std::unique_lock<std::mutex> lock(mutex_);
    cv_.wait_until(lock, std::chrono::steady_clock::now());
    return inside_until_;
  }

  // a method that waits in its own scope leaves nothing held for its callers
  int caller_after_timed_poll_bad() {
    timed_poll();
    return polled_;
  }

  // notify releases nothing
  int read_after_notify_scope_bad() {
    {
      std::unique_lock<std::mutex> lock(mutex_);
      cv_.notify_one();
    }
    return after_notify_;
  }

  int read_inside_notify_ok() {
    std::unique_lock<std::mutex> lock(mutex_);
    cv_.notify_one();
    return inside_notify_;
  }

  // control: no wait and no lock
  int read_unlocked_bad() { return unlocked_; }

 private:
  void timed_poll() {
    std::unique_lock<std::mutex> lock(mutex_);
    cv_.wait_for(lock, millis{5});
  }

  std::mutex mutex_;
  std::condition_variable cv_;
  int after_for_ = 0;
  int inside_for_ = 0;
  int after_until_ = 0;
  int inside_until_ = 0;
  int polled_ = 0;
  int after_notify_ = 0;
  int inside_notify_ = 0;
  int unlocked_ = 0;
};

// A wait on the caller's held guard, passed as a parameter, owns the lock again
// when it returns, so the reads after it are protected. Such a wait keeps its
// summary.
class GuardFormal {
 public:
  void write(int value) {
    std::unique_lock<std::mutex> lock(mutex_);
    a_ = b_ = e_ = f_ = held_ = unguarded_ = value;
    ready_ = true;
  }

  int read_after_wait_for_held_ok(std::unique_lock<std::mutex>& lk) {
    cv_.wait_for(lk, millis{5});
    return a_;
  }

  int read_after_wait_until_held_ok(std::unique_lock<std::mutex>& lk) {
    cv_.wait_until(lk, std::chrono::steady_clock::now());
    return b_;
  }

  int wait_loop_held_ok(std::unique_lock<std::mutex>& lk) {
    for (int tries = 0; tries < 3; tries++) {
      cv_.wait_for(lk, millis{100});
    }
    return e_;
  }

  int read_after_wait_for_pred_held_ok(std::unique_lock<std::mutex>& lk) {
    cv_.wait_for(lk, millis{5}, [this] { return ready_; });
    return f_;
  }

  // control: the guard parameter's credit, with no wait
  int read_held_ok(std::unique_lock<std::mutex>& lk) { return held_; }

  // control: no guard and no lock
  int read_unguarded_bad() { return unguarded_; }

 private:
  std::mutex mutex_;
  std::condition_variable cv_;
  bool ready_ = false;
  int a_ = 0;
  int b_ = 0;
  int e_ = 0;
  int f_ = 0;
  int held_ = 0;
  int unguarded_ = 0;
};

std::mutex data_mutex;

// A program-defined clock or duration representation runs program code inside
// the wait: libc++ calls Clock::now() and compares the duration's count before
// it blocks. Such a wait keeps its body.
struct UnlockingClock {
  using duration = std::chrono::steady_clock::duration;
  using time_point = std::chrono::time_point<UnlockingClock, duration>;
  static time_point now() {
    data_mutex.unlock();
    return time_point{};
  }
};

struct LockingClock {
  using duration = std::chrono::steady_clock::duration;
  using time_point = std::chrono::time_point<LockingClock, duration>;
  static time_point now() {
    data_mutex.lock();
    return time_point{};
  }
};

struct LockingTicks {
  int n;
  LockingTicks(int n) : n(n) {}
};

bool operator<=(LockingTicks a, LockingTicks b) {
  data_mutex.lock();
  return a.n <= b.n;
}

struct UnlockingTicks {
  int n;
  UnlockingTicks(int n) : n(n) {}
};

bool operator<=(UnlockingTicks a, UnlockingTicks b) {
  data_mutex.unlock();
  return a.n <= b.n;
}

class ProgramClock {
 public:
  void write(int value) {
    data_mutex.lock();
    clock_released_ = released_ = clock_taken_ = ticks_taken_ = value;
    ticks_released_ = value;
    data_mutex.unlock();
  }

  int read_after_unlocking_clock_bad(std::unique_lock<std::mutex>& wait_lock) {
    data_mutex.lock();
    cv_.wait_until(wait_lock, UnlockingClock::time_point{});
    return clock_released_;
  }

  // control: the same release, called directly
  int read_after_direct_unlock_bad() {
    data_mutex.lock();
    UnlockingClock::now();
    return released_;
  }

  int read_after_locking_clock_ok(std::unique_lock<std::mutex>& wait_lock) {
    cv_.wait_until(wait_lock, LockingClock::time_point{});
    int value = clock_taken_;
    data_mutex.unlock();
    return value;
  }

  int read_after_locking_ticks_ok(std::unique_lock<std::mutex>& wait_lock) {
    cv_.wait_for(wait_lock,
                 std::chrono::duration<LockingTicks>{LockingTicks{1}});
    int value = ticks_taken_;
    data_mutex.unlock();
    return value;
  }

  // Known false negative: a wait that keeps its body keeps the owns_lock() test
  // of __do_timed_wait too, which leaves a lock counted on the path that
  // blocks, so the release before it is not seen. The clock above releases
  // again after the wait.
  int FN_read_after_unlocking_ticks_bad(
      std::unique_lock<std::mutex>& wait_lock) {
    data_mutex.lock();
    cv_.wait_for(wait_lock,
                 std::chrono::duration<UnlockingTicks>{UnlockingTicks{1}});
    return ticks_released_;
  }

 private:
  std::condition_variable cv_;
  int clock_released_ = 0;
  int released_ = 0;
  int clock_taken_ = 0;
  int ticks_taken_ = 0;
  int ticks_released_ = 0;
};

// condition_variable_any calls the lock's own unlock() and lock(), which may
// be program code. The lock models in this directory's .inferconfig name only
// native_lock() and native_unlock(), so these waits keep their bodies.
class WaitLock {
 public:
  void native_lock() { wait_mutex_.lock(); }
  void native_unlock() { wait_mutex_.unlock(); }

  // defined in another translation unit
  void lock();
  void unlock() {
    data_mutex.unlock();
    native_unlock();
  }

 private:
  std::mutex wait_mutex_;
};

class AcquiringWaitLock {
 public:
  void native_lock() { wait_mutex_.lock(); }
  void native_unlock() { wait_mutex_.unlock(); }

  void lock() {
    native_lock();
    data_mutex.lock();
  }
  void unlock() { native_unlock(); }

 private:
  std::mutex wait_mutex_;
};

class __attribute__((capability("mutex"))) Handle {};
void acquire(Handle* handle) __attribute__((acquire_capability(handle)));

class ProgramLock {
 public:
  void write(int value) {
    data_mutex.lock();
    released_ = acquired_ = annotated_ = value;
    data_mutex.unlock();
  }

  int read_after_releasing_lock_bad(WaitLock& wait_lock) {
    data_mutex.lock();
    cva_.wait(wait_lock);
    return released_;
  }

  int read_after_acquiring_lock_ok(AcquiringWaitLock& wait_lock) {
    cva_.wait(wait_lock);
    int value = acquired_;
    data_mutex.unlock();
    return value;
  }

  // a declined wait keeps the ordinary dispatch, and so its declaration's
  // capability annotation
  int read_after_annotated_wait_bad(Handle& handle) {
    acquire(&handle);
    cva_.wait(handle);
    return annotated_;
  }

 private:
  std::condition_variable_any cva_;
  int released_ = 0;
  int acquired_ = 0;
  int annotated_ = 0;
};

} // namespace condition_variable_wait_libcxx
