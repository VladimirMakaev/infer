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
// clock's now() before and after it blocks, the predicate overloads loop over
// the overloads without one, wait_for's after computing a deadline with
// steady_clock::now(), and condition_variable_any's wait calls the lock's own
// unlock() and lock(). Do not include C++ standard headers: <mutex> pulls in
// the real <condition_variable>.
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
  using duration = chrono::duration<long long, ratio<1, 1000000000>>;
  using time_point = chrono::time_point<steady_clock, duration>;
  static time_point now();
};

// the periods are ignored
template <class Clock, class Duration, class Rep, class Period>
time_point<Clock, Duration> operator+(const time_point<Clock, Duration>& t,
                                      const duration<Rep, Period>& d) {
  return time_point<Clock, Duration>{Duration{t.d_.rep_ + d.count()}};
}

} // namespace chrono

struct mutex {
  void lock();
  void unlock();
};

struct shared_mutex {
  void lock();
  void unlock();
  void lock_shared();
  void unlock_shared();
};

struct defer_lock_t {};
constexpr defer_lock_t defer_lock{};

template <class M>
struct shared_lock {
  explicit shared_lock(M& m);
  ~shared_lock();
  void lock();
  void unlock();
};

template <class M>
struct unique_lock {
  explicit unique_lock(M& m);
  unique_lock(M& m, defer_lock_t);
  ~unique_lock();
  void lock();
  void unlock();
  bool owns_lock() const;
  // exchanges the mutex and ownership, whose fields are left out here: like
  // libc++'s, it touches no lock
  void swap(unique_lock& u) {}
};

template <class M>
void swap(unique_lock<M>& x, unique_lock<M>& y) {
  x.swap(y);
}

[[noreturn]] void __throw_system_error(int ev, const char* what);

enum class cv_status { no_timeout, timeout };

class condition_variable {
 public:
  void notify_one();

  void wait(unique_lock<mutex>& lk);

  template <class Predicate>
  void wait(unique_lock<mutex>& lk, Predicate pred) {
    while (!pred()) {
      wait(lk);
    }
  }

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
    return wait_until(lk, chrono::steady_clock::now() + d, pred);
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

  template <class Clock, class Duration, class Predicate>
  bool wait_until(unique_lock<mutex>& lk,
                  const chrono::time_point<Clock, Duration>& t,
                  Predicate pred) {
    while (!pred()) {
      if (wait_until(lk, t) == cv_status::timeout) {
        return pred();
      }
    }
    return true;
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

// locks the caller's lock again when it goes out of scope
template <class Lock>
struct __relock {
  Lock& lock_;
  explicit __relock(Lock& lock) : lock_(lock) {}
  ~__relock() { lock_.lock(); }
};

class condition_variable_any {
 public:
  template <class Lock>
  void wait(Lock& lock) {
    unique_lock<mutex> internal(mut_);
    lock.unlock();
    __relock<Lock> relock(lock);
    cv_.wait(internal);
  }

 private:
  condition_variable cv_;
  mutex mut_;
};

} // namespace __1
} // namespace std

// android::Mutex is the name of a lock model; this one inherits the lock() and
// unlock() that condition_variable_any calls, and they are program code
namespace android {
struct LockBase {
  std::mutex& wait_mutex;
  std::mutex& data_mutex;
  void lock() { wait_mutex.lock(); }
  void unlock() {
    wait_mutex.unlock();
    data_mutex.unlock();
  }
};
struct Mutex : LockBase {};
} // namespace android

namespace condition_variable_wait_libcxx {

using millis = std::chrono::duration<int, std::ratio<1, 1000>>;

// A wait owns its lock again when it returns, and the lock is released when
// the guard's scope ends: a read after the wait inside the scope is protected,
// a read after the scope is not.
class TimedWaits {
 public:
  void write(int value) {
    std::unique_lock<std::mutex> lock(mutex_);
    after_for_ = inside_for_ = after_for_pred_ = inside_for_pred_ = value;
    after_until_ = inside_until_ = after_until_pred_ = value;
    inside_until_pred_ = polled_ = unlocked_ = value;
    ready_ = true;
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

  int read_after_wait_for_pred_scope_bad() {
    {
      std::unique_lock<std::mutex> lock(mutex_);
      cv_.wait_for(lock, millis{5}, [this] { return ready_; });
    }
    return after_for_pred_;
  }

  int read_inside_wait_for_pred_scope_ok() {
    std::unique_lock<std::mutex> lock(mutex_);
    cv_.wait_for(lock, millis{5}, [this] { return ready_; });
    return inside_for_pred_;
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

  int read_after_wait_until_pred_scope_bad() {
    {
      std::unique_lock<std::mutex> lock(mutex_);
      cv_.wait_until(
          lock, std::chrono::steady_clock::now(), [this] { return ready_; });
    }
    return after_until_pred_;
  }

  int read_inside_wait_until_pred_scope_ok() {
    std::unique_lock<std::mutex> lock(mutex_);
    cv_.wait_until(
        lock, std::chrono::steady_clock::now(), [this] { return ready_; });
    return inside_until_pred_;
  }

  // a method that waits within its own scope leaves no lock held for its
  // callers
  int read_after_call_to_timed_wait_bad() {
    timed_poll();
    return polled_;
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
  bool ready_ = false;
  int after_for_ = 0, inside_for_ = 0, after_for_pred_ = 0;
  int inside_for_pred_ = 0, after_until_ = 0, inside_until_ = 0;
  int after_until_pred_ = 0, inside_until_pred_ = 0, polled_ = 0;
  int unlocked_ = 0;
};

// A wait on a guard that the caller passes in. A guard passed in counts as a
// lock held on entry only in a procedure that touches no lock, and a wait
// touches its lock, so the reads after the wait are reported: RacerD counts
// locks, it does not name them, and the guard may own a mutex other than the
// one guarding the field (see WrongGuard). When the caller does hold the
// field's mutex these reports are false positives. Base reports the untimed
// and condition_variable_any ones too; it was silent on the timed ones only
// because libc++'s timed body left the guard counted (owns_lock()).
class HeldGuard {
 public:
  void write(int value) {
    std::unique_lock<std::mutex> lock(mutex_);
    timed_ = untimed_ = timed_pred_ = any_ = clock_ = other_ = value;
    member_ = deadline_ = after_caller_scope_ = before_ = unlocked_ = value;
    released_ = value;
    ready_ = true;
  }

  int FP_read_after_timed_wait_on_held_guard_ok(
      std::unique_lock<std::mutex>& lock) {
    cv_.wait_for(lock, millis{5});
    return timed_;
  }

  int FP_read_after_wait_on_held_guard_ok(std::unique_lock<std::mutex>& lock) {
    cv_.wait(lock);
    return untimed_;
  }

  int FP_read_after_timed_pred_wait_on_held_guard_ok(
      std::unique_lock<std::mutex>& lock) {
    cv_.wait_for(lock, millis{5}, [this] { return ready_; });
    return timed_pred_;
  }

  int FP_read_after_wait_until_own_deadline_on_held_guard_ok(
      std::unique_lock<std::mutex>& lock) {
    cv_.wait_until(lock, std::chrono::steady_clock::now() + millis{5});
    return deadline_;
  }

  int FP_read_after_any_wait_on_held_guard_ok(
      std::unique_lock<std::mutex>& lock) {
    cva_.wait(lock);
    return any_;
  }

  int read_after_clock_with_guard_bad(std::unique_lock<std::mutex>& deferred) {
    std::chrono::steady_clock::now();
    return clock_;
  }

  int read_before_wait_on_guard_bad(std::unique_lock<std::mutex>& deferred) {
    int value = before_;
    cv_.wait(deferred);
    return value;
  }

  // the guard owns no lock after it is unlocked
  int read_after_unlock_of_waited_guard_bad(
      std::unique_lock<std::mutex>& lock) {
    cv_.wait(lock);
    lock.unlock();
    return unlocked_;
  }

  // a lock released besides the wait
  int read_after_other_mutex_released_bad(std::unique_lock<std::mutex>& lock) {
    wait_mutex_.lock();
    cv_.wait(lock);
    wait_mutex_.unlock();
    return released_;
  }

  // the wait owns wait_mutex_ again, which says nothing of the guard passed in
  int read_after_wait_on_other_mutex_bad(
      std::unique_lock<std::mutex>& deferred) {
    cva_.wait(wait_mutex_);
    return other_;
  }

  // nor does a wait with a predicate on another guard
  int read_after_pred_wait_on_member_guard_bad(
      std::unique_lock<std::mutex>& deferred) {
    cv_.wait(*member_lock_, [this] { return ready_; });
    return member_;
  }

  int read_after_scope_of_held_guard_bad() {
    {
      std::unique_lock<std::mutex> lock(mutex_);
      FP_read_after_timed_wait_on_held_guard_ok(lock);
    }
    return after_caller_scope_;
  }

 private:
  std::mutex mutex_;
  std::mutex wait_mutex_;
  std::condition_variable cv_;
  std::condition_variable_any cva_;
  std::unique_lock<std::mutex>* member_lock_ = nullptr;
  bool ready_ = false;
  int timed_ = 0, untimed_ = 0, timed_pred_ = 0, any_ = 0, clock_ = 0;
  int other_ = 0, member_ = 0, deadline_ = 0, after_caller_scope_ = 0;
  int before_ = 0, unlocked_ = 0, released_ = 0;
};

// a wait in a procedure of its own
struct MyConditionVariable {
  std::condition_variable cv;
  void wait(std::unique_lock<std::mutex>& lock) { cv.wait(lock); }
};

// Each wrapper waits on member_lock_, which owns wait_mutex_ and not the
// mutex_ that protects the fields; the guard passed in may own no lock.
class WaitWrappers {
 public:
  void write(int value) {
    std::unique_lock<std::mutex> lock(mutex_);
    plain_ = timed_ = any_ = pred_ = custom_ = held_ = value;
    ready_ = true;
  }

  void wait_helper(std::unique_lock<std::mutex>& lock) { cv_.wait(lock); }

  void timed_wait_helper(std::unique_lock<std::mutex>& lock) {
    cv_.wait_for(lock, millis{5});
  }

  void any_wait_helper(std::unique_lock<std::mutex>& lock) { cva_.wait(lock); }

  void pred_wait_helper(std::unique_lock<std::mutex>& lock) {
    cv_.wait(lock, [this] { return ready_; });
  }

  int read_after_wait_helper_on_member_bad(
      std::unique_lock<std::mutex>& deferred) {
    wait_helper(*member_lock_);
    return plain_;
  }

  int read_after_timed_wait_helper_on_member_bad(
      std::unique_lock<std::mutex>& deferred) {
    timed_wait_helper(*member_lock_);
    return timed_;
  }

  int read_after_any_wait_helper_on_member_bad(
      std::unique_lock<std::mutex>& deferred) {
    any_wait_helper(*member_lock_);
    return any_;
  }

  int read_after_pred_wait_helper_on_member_bad(
      std::unique_lock<std::mutex>& deferred) {
    pred_wait_helper(*member_lock_);
    return pred_;
  }

  int read_after_custom_wait_on_member_bad(
      std::unique_lock<std::mutex>& deferred) {
    custom_cv_.wait(*member_lock_);
    return custom_;
  }

  // a guard passed in is not known to own the field's mutex (see HeldGuard)
  int FP_read_after_wait_helper_on_held_guard_ok(
      std::unique_lock<std::mutex>& lock) {
    wait_helper(lock);
    return held_;
  }

 private:
  std::mutex mutex_;
  std::condition_variable cv_;
  std::condition_variable_any cva_;
  MyConditionVariable custom_cv_;
  std::unique_lock<std::mutex>* member_lock_ = nullptr;
  bool ready_ = false;
  int plain_ = 0, timed_ = 0, any_ = 0, pred_ = 0, custom_ = 0, held_ = 0;
};

// A guard passed in may be exchanged with a guard that owns another lock for
// the wait and exchanged back, or not be waited on at all on some path.
class RebindAndBranches {
 public:
  void write(int value) {
    std::unique_lock<std::mutex> lock(mutex_);
    swapped_ = std_swapped_ = timed_swapped_ = conditional_ = value;
    other_branch_ = loop_ = value;
    ready_ = true;
  }

  int read_after_wait_on_swapped_guard_bad(
      std::unique_lock<std::mutex>& deferred) {
    deferred.swap(*member_lock_);
    cv_.wait(deferred);
    deferred.swap(*member_lock_);
    return swapped_;
  }

  int read_after_wait_on_std_swapped_guard_bad(
      std::unique_lock<std::mutex>& deferred) {
    std::swap(deferred, *member_lock_);
    cv_.wait(deferred);
    std::swap(deferred, *member_lock_);
    return std_swapped_;
  }

  int read_after_timed_wait_on_swapped_guard_bad(
      std::unique_lock<std::mutex>& deferred) {
    deferred.swap(*member_lock_);
    cv_.wait_for(deferred, millis{5});
    deferred.swap(*member_lock_);
    return timed_swapped_;
  }

  int read_after_conditional_wait_bad(std::unique_lock<std::mutex>& deferred,
                                      bool should_wait) {
    if (should_wait) {
      cv_.wait(deferred);
    }
    return conditional_;
  }

  int read_on_branch_without_wait_bad(std::unique_lock<std::mutex>& deferred,
                                      bool should_wait) {
    if (should_wait) {
      cv_.wait(deferred);
      return 0;
    }
    std::chrono::steady_clock::now();
    return other_branch_;
  }

  // see HeldGuard
  int FP_read_after_wait_loop_on_held_guard_ok(
      std::unique_lock<std::mutex>& lock) {
    while (!ready_) {
      cv_.wait(lock);
    }
    return loop_;
  }

 private:
  std::mutex mutex_;
  std::condition_variable cv_;
  std::unique_lock<std::mutex>* member_lock_ = nullptr;
  bool ready_ = false;
  int swapped_ = 0, std_swapped_ = 0, timed_swapped_ = 0, conditional_ = 0;
  int other_branch_ = 0, loop_ = 0;
};

// The guard waited on owns another mutex than data_mutex_, which guards the
// fields: each caller binds it to such a mutex. The callers hold that mutex,
// which RacerD counts for the read, so the race is reported in the callee.
class WrongGuard {
 public:
  void write(int value) {
    std::unique_lock<std::mutex> lock(data_mutex_);
    plain_ = shared_ = joined_ = writer_mutex_ = value;
  }

  int read_after_wait_bad(std::unique_lock<std::mutex>& lock) {
    cv_.wait(lock);
    return plain_;
  }

  int call_with_other_mutex() {
    std::unique_lock<std::mutex> lock(wait_mutex_);
    return read_after_wait_bad(lock);
  }

  int read_after_shared_wait_bad(std::shared_lock<std::shared_mutex>& lock) {
    cva_.wait(lock);
    return shared_;
  }

  int call_with_shared_mutex() {
    std::shared_lock<std::shared_mutex> lock(shared_wait_mutex_);
    return read_after_shared_wait_bad(lock);
  }

  // a different guard is waited on in each branch
  int read_after_join_bad(std::unique_lock<std::mutex>& first,
                          std::unique_lock<std::mutex>& second,
                          bool choice) {
    if (choice) {
      cv_.wait(first);
    } else {
      second_cv_.wait(second);
    }
    return joined_;
  }

  int call_with_two_other_mutexes(bool choice) {
    std::unique_lock<std::mutex> first(wait_mutex_);
    std::unique_lock<std::mutex> second(second_wait_mutex_);
    return read_after_join_bad(first, second, choice);
  }

  // control: here the caller binds the guard to data_mutex_ (see HeldGuard)
  int FP_read_after_wait_on_writer_mutex_ok(
      std::unique_lock<std::mutex>& lock) {
    writer_cv_.wait(lock);
    return writer_mutex_;
  }

  int call_with_writer_mutex_ok() {
    std::unique_lock<std::mutex> lock(data_mutex_);
    return FP_read_after_wait_on_writer_mutex_ok(lock);
  }

 private:
  std::mutex data_mutex_, wait_mutex_, second_wait_mutex_;
  std::shared_mutex shared_wait_mutex_;
  std::condition_variable cv_, second_cv_, writer_cv_;
  std::condition_variable_any cva_;
  int plain_ = 0, shared_ = 0, joined_ = 0, writer_mutex_ = 0;
};

// the same guard passed as two formals: swapping one rebinds the other
class FormalAlias {
 public:
  void write(int value) {
    std::unique_lock<std::mutex> lock(data_mutex_);
    value_ = value;
  }

  int read_after_swap_through_alias_bad(std::unique_lock<std::mutex>& waited,
                                        std::unique_lock<std::mutex>& alias,
                                        std::unique_lock<std::mutex>& other) {
    alias.swap(other);
    cv_.wait(waited);
    return value_;
  }

  int call_with_aliased_guard() {
    std::unique_lock<std::mutex> deferred(data_mutex_, std::defer_lock);
    std::unique_lock<std::mutex> held(wait_mutex_);
    return read_after_swap_through_alias_bad(deferred, deferred, held);
  }

 private:
  std::mutex data_mutex_, wait_mutex_;
  std::condition_variable cv_;
  int value_ = 0;
};

// the predicate releases data_mutex_, which the caller holds
class WaitPredicate {
 public:
  void write(int value) {
    std::unique_lock<std::mutex> lock(data_mutex_);
    value_ = value;
  }

  int read_after_predicate_releases_lock_bad(
      std::unique_lock<std::mutex>& lock) {
    cv_.wait(lock, [this] {
      data_mutex_.unlock();
      return true;
    });
    return value_;
  }

  int call_holding_data_mutex() {
    std::unique_lock<std::mutex> lock(wait_mutex_);
    data_mutex_.lock();
    return read_after_predicate_releases_lock_bad(lock);
  }

 private:
  std::mutex data_mutex_, wait_mutex_;
  std::condition_variable cv_;
  int value_ = 0;
};

// a mutex whose lock() and unlock() do nothing: a guard over it owns no real
// lock, so a wait on that guard is analysed with its body
struct NoOpMutex {
  void lock() {}
  void unlock() {}
};

class GuardOfProgramMutex {
 public:
  void write(int value) {
    std::unique_lock<std::mutex> lock(mutex_);
    value_ = value;
  }

  int read_after_wait_on_guard_of_no_op_mutex_bad(
      std::unique_lock<NoOpMutex>& lock) {
    cva_.wait(lock);
    return value_;
  }

 private:
  std::mutex mutex_;
  std::condition_variable_any cva_;
  int value_ = 0;
};

std::mutex data_mutex;

// A program-defined clock runs program code inside the wait, so such a wait is
// analysed with its body. Here the clock releases a lock the caller holds.
struct ReleasingClock {
  using duration = std::chrono::steady_clock::duration;
  using time_point = std::chrono::time_point<ReleasingClock, duration>;
  static time_point now() {
    data_mutex.unlock();
    return time_point{};
  }
};

// condition_variable_any calls the lock's unlock() and lock(), which here are
// program code: lock() also takes data_mutex
struct AcquiringLock {
  void lock() { data_mutex.lock(); }
  void unlock() {}
};

class ProgramCode {
 public:
  void write(int value) {
    data_mutex.lock();
    released_ = acquired_ = inherited_ = value;
    data_mutex.unlock();
  }

  int read_after_wait_on_releasing_clock_bad(
      std::unique_lock<std::mutex>& wait_lock) {
    data_mutex.lock();
    cv_.wait_until(wait_lock, ReleasingClock::time_point{});
    return released_;
  }

  int read_after_wait_on_acquiring_lock_ok(AcquiringLock& wait_lock) {
    cva_.wait(wait_lock);
    int value = acquired_;
    data_mutex.unlock();
    return value;
  }

  // the wait releases data_mutex through the inherited unlock()
  int read_after_wait_on_inherited_unlock_bad() {
    android::Mutex wait_lock{{wait_mutex_, data_mutex}};
    data_mutex.lock();
    wait_mutex_.lock();
    cva_.wait(wait_lock);
    wait_mutex_.unlock();
    return inherited_;
  }

 private:
  std::mutex wait_mutex_;
  std::condition_variable cv_;
  std::condition_variable_any cva_;
  int released_ = 0, acquired_ = 0, inherited_ = 0;
};

// condition_variable_any on a guard, whose unlock() and lock() are models
class AnyWait {
 public:
  void write(int value) {
    std::unique_lock<std::mutex> lock(mutex_);
    after_ = inside_ = value;
  }

  int read_after_wait_scope_bad() {
    {
      std::unique_lock<std::mutex> lock(mutex_);
      cva_.wait(lock);
    }
    return after_;
  }

  int read_inside_wait_scope_ok() {
    std::unique_lock<std::mutex> lock(mutex_);
    cva_.wait(lock);
    return inside_;
  }

 private:
  std::mutex mutex_;
  std::condition_variable_any cva_;
  int after_ = 0, inside_ = 0;
};

} // namespace condition_variable_wait_libcxx
