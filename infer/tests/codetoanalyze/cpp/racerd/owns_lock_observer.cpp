/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <array>
#include <chrono>
#include <mutex>
#include <shared_mutex>
#include <thread>

// owns_lock() observes whether a guard owns its mutex; it acquires nothing. These shapes were
// written against an exact lock count that was kept beside the usual one, so the comments below
// speak of that count, and the FP_/FN_ names record its verdicts. The expected results record what
// RacerD reports today, which counts a successful owns_lock() as an acquisition. Each writer holds
// the mutex its readers hold.
namespace owns_lock_observer {

using Lock = std::unique_lock<std::mutex>;

[[noreturn]] void die();

void wait_like(Lock& lock) {
  if (!lock.owns_lock()) {
    die();
  }
}

// A condition-variable timed wait as libc++ writes it: wait_for calls the predicate loop of
// wait_until, which calls the timed wait, which checks owns_lock() and hands only the mutex on.
void native_wait(std::mutex* mutex);
bool timed_out();

void do_timed_wait(Lock& lock) {
  if (!lock.owns_lock()) {
    die();
  }
  native_wait(lock.mutex());
}

bool wait_until(Lock& lock) {
  do_timed_wait(lock);
  return !timed_out();
}

// when the predicate holds at once, nothing is observed
template <typename Predicate>
bool wait_until(Lock& lock, Predicate predicate) {
  while (!predicate()) {
    if (!wait_until(lock)) {
      return predicate();
    }
  }
  return true;
}

template <typename Predicate>
bool wait_for(Lock& lock, Predicate predicate) {
  return wait_until(lock, predicate);
}

class TimedWait {
 public:
  void start() {
    thread_ = std::thread([this]() {
      while (true) {
        {
          Lock lock(mutex_);
          wait_for(lock, [this] { return ready_; });
        }
        if (read_after_timed_wait_bad()) {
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
  bool read_after_timed_wait_bad() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
  std::thread thread_;
};

// the helper is called after the timed wait, while the guard still holds the lock
class InsideTimedWait {
 public:
  void start() {
    thread_ = std::thread([this]() {
      while (true) {
        Lock lock(mutex_);
        wait_for(lock, [this] { return ready_; });
        if (read_inside_timed_wait_ok()) {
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
  bool read_inside_timed_wait_ok() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
  std::thread thread_;
};

class DirectObserve {
 public:
  void write(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

  int read_after_observed_scope_bad() {
    {
      Lock lock(mutex_);
      if (!lock.owns_lock()) {
        die();
      }
    }
    return value_;
  }

 private:
  std::mutex mutex_;
  int value_ = 0;
};

// Six locks at once: the count saturates at five, so the exact count overflows for good and the
// verdict is the capped count's.
class Saturation {
 public:
  void write(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

  int read_while_held_ok() {
    Lock held(mutex_);
    {
      Lock a(a_);
      Lock b(b_);
      Lock c(c_);
      Lock d(d_);
      { Lock e(e_); }
      wait_like(held);
    }
    return value_;
  }

  // every guard followed: their releases are the exact count's own, so only the overflow at the
  // sixth lock keeps the writer's mutex held
  int read_while_held_all_observed_ok() {
    Lock held(mutex_);
    {
      Lock a(a_);
      wait_like(a);
      Lock b(b_);
      wait_like(b);
      Lock c(c_);
      wait_like(c);
      Lock d(d_);
      wait_like(d);
      {
        Lock e(e_);
        wait_like(e);
      }
      wait_like(held);
    }
    return value_;
  }

  void read_through_helper() {
    mutex_.lock();
    {
      Lock a(a_);
      Lock b(b_);
      Lock c(c_);
      Lock d(d_);
      { Lock e(e_); }
      if (!d.owns_lock()) {
        die();
      }
    }
    (void)read_through_helper_ok();
    mutex_.unlock();
  }

  // the capped count reads zero after six acquisitions and five releases
  int FP_read_while_held_without_observation_ok() {
    Lock held(mutex_);
    {
      Lock a(a_);
      Lock b(b_);
      Lock c(c_);
      Lock d(d_);
      { Lock e(e_); }
    }
    return value_;
  }

 protected:
  int read_through_helper_ok() { return value_; }

 private:
  std::mutex mutex_, a_, b_, c_, d_, e_;
  int value_ = 0;
};

// A guard handed to something the lock model does not see may give up its mutex without
// unlocking it, which the mutex's unlock() then releases.
class IndirectRelease {
  struct Dropper {
    Lock* lock;
    void drop() const { lock->release(); }
  };

  struct MutableHolder {
    mutable Lock* lock;
    void drop() const { lock->release(); }
  };

  struct ConstAction {
    Lock* lock;
    mutable bool called = false;
    void run() const {
      (void)lock->release();
      called = true;
    }
  };

  static void release_array_element(const std::array<Lock*, 1>& storage) {
    (void)storage[0]->release();
  }

 public:
  void write(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

  int read_after_const_method_release_ok() {
    {
      Lock lock(mutex_);
      wait_like(lock);
      const Dropper dropper{&lock};
      dropper.drop();
    }
    int value = value_;
    mutex_.unlock();
    return value;
  }

  int read_after_mutable_member_release_ok() {
    {
      Lock lock(mutex_);
      const MutableHolder holder{&lock};
      wait_like(lock);
      holder.drop();
    }
    int value = value_;
    mutex_.unlock();
    return value;
  }

  int read_after_lambda_release_ok() {
    {
      Lock lock(mutex_);
      auto drop = [&lock] { lock.release(); };
      wait_like(lock);
      drop();
    }
    int value = value_;
    mutex_.unlock();
    return value;
  }

  int read_after_array_release_ok() {
    {
      Lock lock(mutex_);
      Lock* locks[1] = {&lock};
      wait_like(lock);
      locks[0]->release();
    }
    int value = value_;
    mutex_.unlock();
    return value;
  }

  // the guard escapes before the deferred guard acquires its mutex
  void read_after_deferred_const_call() {
    {
      Lock lock(mutex_, std::defer_lock);
      const ConstAction action{&lock};
      lock.lock();
      if (!lock.owns_lock()) {
        die();
      }
      action.run();
    }
    (void)read_after_deferred_const_call_ok();
    mutex_.unlock();
  }

  void read_after_deferred_lambda_call() {
    {
      Lock lock(mutex_, std::defer_lock);
      auto action = [&lock] { (void)lock.release(); };
      lock.lock();
      if (!lock.owns_lock()) {
        die();
      }
      action();
    }
    (void)read_after_deferred_lambda_call_ok();
    mutex_.unlock();
  }

  void read_after_deferred_container_call() {
    {
      Lock lock(mutex_, std::defer_lock);
      const std::array<Lock*, 1> storage{&lock};
      lock.lock();
      if (!lock.owns_lock()) {
        die();
      }
      release_array_element(storage);
    }
    (void)read_after_deferred_container_call_ok();
    mutex_.unlock();
  }

 protected:
  int read_after_deferred_const_call_ok() { return value_; }
  int read_after_deferred_lambda_call_ok() { return value_; }
  int read_after_deferred_container_call_ok() { return value_; }

 private:
  std::mutex mutex_;
  int value_ = 0;
};

struct Consumer {
  virtual void consume(Lock& lock) = 0;
  virtual ~Consumer() = default;
};

struct Releaser final : Consumer {
  void consume(Lock& lock) override { lock.release(); }
};

static void observe_then_dispatch(Lock& lock, Consumer& consumer) {
  bool held = lock.owns_lock();
  consumer.consume(lock);
  if (!held) {
    die();
  }
}

static void dispatch_then_observe(Lock& observed, Lock& relinquished, Consumer& consumer) {
  consumer.consume(relinquished);
  if (!observed.owns_lock()) {
    die();
  }
}

// A virtual call receiving the guard may give it up.
class Virtual {
 public:
  explicit Virtual(Consumer* consumer) : consumer_(consumer) {}

  void write(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

  int read_after_virtual_ok() {
    {
      Lock lock(mutex_);
      bool held = lock.owns_lock();
      consumer_->consume(lock);
      if (!held) {
        return 0;
      }
    }
    int value = value_;
    mutex_.unlock();
    return value;
  }

  void read_after_virtual_in_callee(Consumer& consumer) {
    {
      Lock lock(mutex_);
      observe_then_dispatch(lock, consumer);
    }
    (void)read_after_virtual_in_callee_ok();
    mutex_.unlock();
  }

  void read_after_distinct_formals(Consumer& consumer) {
    {
      Lock checked(other_);
      Lock released(mutex_);
      dispatch_then_observe(checked, released, consumer);
    }
    (void)read_after_distinct_formals_ok();
    mutex_.unlock();
  }

 protected:
  int read_after_virtual_in_callee_ok() { return value_; }
  int read_after_distinct_formals_ok() { return value_; }

 private:
  std::mutex mutex_, other_;
  int value_ = 0;
  Consumer* consumer_;
};

void run_releaser(Virtual& checked) {
  Releaser releaser;
  checked.read_after_virtual_in_callee(releaser);
  checked.read_after_distinct_formals(releaser);
}

// The first iteration takes the mutex, the later ones read under it.
class Loop {
 public:
  void write(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

  int read_on_second_iteration_ok(int n) {
    Lock lock(mutex_, std::defer_lock);
    int value = 0;
    for (int i = 0; i < n; i++) {
      if (lock.owns_lock()) {
        value += helper_ok();
      } else {
        lock.lock();
      }
    }
    return value;
  }

  int direct_read_on_second_iteration_ok(int n) {
    Lock lock(mutex_, std::defer_lock);
    int value = 0;
    for (int i = 0; i < n; i++) {
      if (lock.owns_lock()) {
        value += value_;
      } else {
        lock.lock();
      }
    }
    return value;
  }

  // The first iteration takes the mutex and skips the read, which the later ones make under it.
  // The analysis does not follow [ready], so it also sees a first iteration that reads with no lock
  // held. The guard observed before the loop does not make that path count: the exact lock count
  // only refines what an iteration does itself, and the frontier count keeps the read credited.
  void read_after_observation_then_lock_in_loop() {
    {
      Lock lock(other_);
      if (!lock.owns_lock()) {
        die();
      }
    }
    bool ready = false;
    for (int i = 0; i < 2; ++i) {
      if (!ready) {
        mutex_.lock();
        ready = true;
        continue;
      }
      (void)read_in_loop_after_observation_ok();
    }
    mutex_.unlock();
  }

  // the same loop without the observed scope is reported by both counts
  void FP_read_after_lock_in_loop() {
    bool ready = false;
    for (int i = 0; i < 2; ++i) {
      if (!ready) {
        mutex_.lock();
        ready = true;
        continue;
      }
      (void)FP_read_in_loop_ok();
    }
    mutex_.unlock();
  }

 protected:
  int helper_ok() { return value_; }
  int read_in_loop_after_observation_ok() { return value_; }
  int FP_read_in_loop_ok() { return value_; }

 private:
  std::mutex mutex_, other_;
  int value_ = 0;
};

// The observation is the only evidence that the lock is held.
class ObservationIsEvidence {
 public:
  void write(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

  int try_to_lock_then_observe_ok() {
    Lock lock(mutex_, std::try_to_lock);
    if (lock.owns_lock()) {
      return value_;
    }
    return 0;
  }

  int adopt_then_observe_ok() {
    mutex_.lock();
    Lock lock(mutex_, std::adopt_lock);
    if (lock.owns_lock()) {
      return value_;
    }
    return 0;
  }

  int read_inside_wait_scope_ok() {
    Lock lock(mutex_);
    wait_like(lock);
    return value_;
  }

  int try_to_lock_unchecked_bad() {
    Lock lock(mutex_, std::try_to_lock);
    return value_;
  }

 private:
  std::mutex mutex_;
  int value_ = 0;
};

// The observed guard holds another mutex; the read holds the writer's mutex throughout.
class TwoMutexes {
 public:
  void write(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

  int read_under_other_mutex_ok() {
    mutex_.lock();
    {
      Lock lock(other_);
      wait_like(lock);
    }
    int value = value_;
    mutex_.unlock();
    return value;
  }

  // A guard that owns nothing, or no longer, is destroyed: the count that takes an observation as
  // an acquisition releases a lock all the same, which the exact count cannot attribute either, so
  // it holds as many locks as that count afterwards.
  int read_after_unowned_guard_destroyed_ok() {
    mutex_.lock();
    {
      Lock lock(other_);
      wait_like(lock);
    }
    { Lock unowned(third_, std::defer_lock); }
    int value = value_;
    mutex_.unlock();
    return value;
  }

  int read_after_unlocked_guard_destroyed_ok() {
    mutex_.lock();
    {
      Lock lock(other_);
      wait_like(lock);
    }
    {
      Lock unlocked(third_);
      unlocked.unlock();
    }
    int value = value_;
    mutex_.unlock();
    return value;
  }

  void read_after_conditional_acquire() {
    {
      Lock lock(other_);
      wait_like(lock);
    }
    take(true);
    (void)read_after_conditional_acquire_ok();
    mutex_.unlock();
  }

 protected:
  int read_after_conditional_acquire_ok() { return value_; }

 private:
  void take(bool lock) {
    if (lock) {
      mutex_.lock();
    }
  }

  std::mutex mutex_, other_, third_;
  int value_ = 0;
};

struct Observer {
  virtual void observe(Lock& lock) {
    if (!lock.owns_lock()) {
      die();
    }
  }
  virtual ~Observer() = default;
};

void unlock_formal(Lock& lock) { lock.unlock(); }

void observe_recursively(Lock& lock, unsigned depth) {
  if (!lock.owns_lock()) {
    die();
  }
  if (depth != 0) {
    observe_recursively(lock, depth - 1);
  }
}

// Guards the exact count does not follow: they keep the verdict of the count that takes an
// observation as an acquisition, which misses these races.
class Unfollowed {
 public:
  void write(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

  // an observer reached through a virtual call
  int FN_read_after_virtual_observer_bad(Observer& observer) {
    {
      Lock lock(mutex_);
      observer.observe(lock);
    }
    return value_;
  }

  // a callee that unlocks the guard is not an observer
  int FN_read_after_callee_unlock_bad() {
    Lock lock(mutex_);
    wait_like(lock);
    unlock_formal(lock);
    return value_;
  }

  // a recursive observer has no summary to trust
  int FN_read_after_recursive_observer_bad() {
    {
      Lock lock(mutex_);
      observe_recursively(lock, 2);
    }
    return value_;
  }

 private:
  std::mutex mutex_;
  int value_ = 0;
};

// The exact count drops only for a release it can attribute: the release of a guard it follows and
// knows to own its mutex, a mutex unlocked by name, or a callee's own such release. A guard that may
// own nothing (default-constructed, deferred, timed, adopted, or escaping) releases nothing for it.

// a race frontier reports whose only protected write follows an observed scope is still reported
class StaleWitness {
 public:
  void write_bad(int value) {
    {
      Lock lock(other_);
      wait_like(lock);
    }
    value_ = value;
  }

  int read_bad() { return value_; }

 private:
  std::mutex other_;
  int value_ = 0;
};

class EmptyGuards {
 public:
  void write(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

  // the writer's mutex is held throughout; the empty guard releases nothing
  int read_under_lock_after_empty_guard_ok() {
    std::lock_guard<std::mutex> held(mutex_);
    { Lock empty; }
    {
      Lock lock(other_);
      wait_like(lock);
    }
    return value_;
  }

  int read_after_held_scope_bad() {
    int value;
    {
      std::lock_guard<std::mutex> held(mutex_);
      { Lock empty; }
      {
        Lock lock(other_);
        wait_like(lock);
      }
      value = value_;
    }
    return value + value_;
  }

  int read_under_adopted_lock_ok() {
    mutex_.lock();
    { Lock deferred(other_, std::defer_lock); }
    Lock adopted(mutex_, std::adopt_lock);
    wait_like(adopted);
    return value_;
  }

  int read_under_lock_after_timed_scope_ok(std::chrono::milliseconds timeout) {
    Lock held(mutex_);
    {
      std::unique_lock<std::timed_mutex> timed(timed_, std::defer_lock);
      if (timed.try_lock_for(timeout)) {
        timed.unlock();
      }
    }
    {
      Lock lock(other_);
      wait_like(lock);
    }
    return value_;
  }

  // a saved answer is about the guard as it was, not after it locks
  int read_after_saved_query_ok() {
    Lock held(mutex_, std::defer_lock);
    const bool was_owned = held.owns_lock();
    held.lock();
    if (was_owned) {
      die();
    }
    {
      Lock lock(other_);
      wait_like(lock);
    }
    return value_;
  }

  int read_unlocked_bad() { return value_; }

 private:
  std::mutex mutex_, other_;
  std::timed_mutex timed_;
  int value_ = 0;
};

class SharedReader {
 public:
  void write(int value) {
    std::lock_guard<std::shared_mutex> lock(mutex_);
    value_ = value;
  }

  int read_under_shared_lock_ok() {
    std::shared_lock<std::shared_mutex> reader(mutex_);
    { Lock empty; }
    {
      Lock lock(other_);
      wait_like(lock);
    }
    return value_;
  }

 private:
  std::shared_mutex mutex_;
  std::mutex other_;
  int value_ = 0;
};

void release_then_observe(Lock& lock, std::mutex& held) {
  held.unlock();
  wait_like(lock);
}

void observe_then_release(Lock& lock, std::mutex& held) {
  wait_like(lock);
  held.unlock();
}

// a callee that unlocks the caller's mutex by name releases it for the exact count too
class CalleeRelease {
 public:
  void write(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

  int read_after_release_before_observation_bad() {
    other_.lock();
    {
      Lock lock(mutex_);
      release_then_observe(lock, other_);
    }
    return value_;
  }

  int read_after_release_after_observation_bad() {
    other_.lock();
    {
      Lock lock(mutex_);
      observe_then_release(lock, other_);
    }
    return value_;
  }

  int read_under_guard_after_release_ok() {
    other_.lock();
    Lock lock(mutex_);
    observe_then_release(lock, other_);
    return value_;
  }

 private:
  std::mutex mutex_, other_;
  int value_ = 0;
};

} // namespace owns_lock_observer
