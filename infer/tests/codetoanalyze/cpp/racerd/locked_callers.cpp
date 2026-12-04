/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <array>
#include <mutex>

// A helper may only be credited with its callers' lock when the callers really hold it. Two
// helpers that call only each other have no locked caller outside the cycle, so neither may be
// credited on the strength of the other. This is already the intended behaviour; it is here so
// that a change to how callers are enumerated cannot quietly lose it.
namespace locked_callers {

class Cycle {
 public:
  void tick_ok() {
    std::lock_guard<std::mutex> lock(mutex_);
    x_ = x_ + 1;
  }

 protected:
  void ping_bad(int n) {
    x_ = x_ + 1;
    if (n > 0) {
      pong_bad(n - 1);
    }
  }

  void pong_bad(int n) {
    x_ = x_ + 1;
    if (n > 0) {
      ping_bad(n - 1);
    }
  }

 private:
  std::mutex mutex_;
  int x_ = 0;
};

[[noreturn]] void wait_check_failed();
void wait_blocks();

// stands for a condition variable, whose timed waits check that the guard owns its lock
struct Waiter {
  void wait(std::unique_lock<std::mutex>& guard) {
    if (!guard.owns_lock()) {
      wait_check_failed();
    }
    wait_blocks();
  }
};

// A successful owns_lock() counts the guard's lock a second time, and that count outlives the
// guard. A helper whose caller holds nothing but such a count is not credited with a lock.
class AfterQuery {
 public:
  void wait_then_read() {
    {
      std::unique_lock<std::mutex> guard(mutex_);
      waiter_.wait(guard);
    }
    (void)read_after_wait_bad();
  }

  void query_then_read() {
    {
      std::unique_lock<std::mutex> guard(mutex_);
      if (!guard.owns_lock()) {
        wait_check_failed();
      }
    }
    (void)read_after_query_bad();
  }

  void read_on_either_path(bool locked) {
    std::unique_lock<std::mutex> outer(mutex_, std::defer_lock);
    if (locked) {
      outer.lock();
    } else {
      std::unique_lock<std::mutex> inner(mutex_);
      waiter_.wait(inner);
    }
    (void)FN_read_on_one_unlocked_path_bad();
  }

  void wait_then_read_locked() {
    std::unique_lock<std::mutex> guard(mutex_);
    waiter_.wait(guard);
    (void)read_under_lock_ok();
  }

  void try_then_read() {
    std::unique_lock<std::mutex> guard(mutex_, std::try_to_lock);
    if (guard.owns_lock()) {
      (void)read_if_owned_ok();
    }
  }

  void write(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    a_ = value;
    b_ = value;
    c_ = value;
    d_ = value;
    e_ = value;
  }

 protected:
  int read_after_wait_bad() { return a_; }

  int read_after_query_bad() { return b_; }

  // the path that holds the lock keeps the credit at the join
  int FN_read_on_one_unlocked_path_bad() { return c_; }

  int read_under_lock_ok() { return d_; }

  int read_if_owned_ok() { return e_; }

 private:
  std::mutex mutex_;
  Waiter waiter_;
  int a_ = 0;
  int b_ = 0;
  int c_ = 0;
  int d_ = 0;
  int e_ = 0;
};

static void relinquish(std::unique_lock<std::mutex>& guard) { (void)guard.release(); }

static void pass_guard(std::unique_lock<std::mutex>& from, std::unique_lock<std::mutex>& to) {
  to = std::move(from);
}

static void exchange_guards(std::unique_lock<std::mutex>& from,
                            std::unique_lock<std::mutex>& to) {
  to.swap(from);
}

// a guard handed on by a callee no longer proves that it holds the lock
class HandedOn {
 public:
  void read_after_release() {
    {
      std::unique_lock<std::mutex> guard(mutex_);
      if (!guard.owns_lock()) {
        wait_check_failed();
      }
      relinquish(guard);
    }
    (void)read_released_ok();
    mutex_.unlock();
  }

  void read_after_move() {
    std::unique_lock<std::mutex> out;
    {
      std::unique_lock<std::mutex> from(mutex_);
      if (!from.owns_lock()) {
        wait_check_failed();
      }
      pass_guard(from, out);
    }
    (void)read_moved_ok();
  }

  void read_after_swap() {
    std::unique_lock<std::mutex> out;
    {
      std::unique_lock<std::mutex> from(mutex_);
      if (!from.owns_lock()) {
        wait_check_failed();
      }
      exchange_guards(from, out);
    }
    (void)read_swapped_ok();
  }

  void write(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    a_ = value;
    b_ = value;
    c_ = value;
  }

 protected:
  int read_released_ok() { return a_; }

  int read_moved_ok() { return b_; }

  int read_swapped_ok() { return c_; }

 private:
  std::mutex mutex_;
  int a_ = 0;
  int b_ = 0;
  int c_ = 0;
};

// every feasible path holds the lock, even if some infeasible combination of branches does not
class FeasiblePaths {
 public:
  void read_after_correlated_locks(bool early) {
    std::unique_lock<std::mutex> guard(mutex_, std::defer_lock);
    if (early) {
      guard.lock();
    }
    query_other();
    if (!early) {
      guard.lock();
    }
    (void)read_correlated_ok();
  }

  void read_after_constant_argument() {
    take(true);
    (void)read_constant_ok();
    mutex_.unlock();
  }

  void read_on_two_receivers() {
    query_other();
    FeasiblePaths scratch;
    (void)scratch.read_shared_ok();
    std::lock_guard<std::mutex> lock(mutex_);
    (void)read_shared_ok();
  }

  void write(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    x_ = value;
    y_ = value;
    z_ = value;
  }

 protected:
  int read_correlated_ok() { return x_; }

  int read_constant_ok() { return y_; }

  int read_shared_ok() { return z_; }

 private:
  void query_other() {
    std::unique_lock<std::mutex> other(other_);
    if (!other.owns_lock()) {
      wait_check_failed();
    }
  }

  void take(bool use_mutex) {
    if (use_mutex) {
      mutex_.lock();
    } else {
      query_other();
    }
  }

  std::mutex mutex_;
  std::mutex other_;
  int x_ = 0;
  int y_ = 0;
  int z_ = 0;
};

// counts that no query doubled keep their credit
class CountedLocks {
 public:
  void read_after_partial_unlock() {
    recursive_.lock();
    recursive_.lock();
    recursive_.unlock();
    (void)read_recursive_ok();
    recursive_.unlock();
  }

  void read_after_releasing_other() {
    std::lock(other_, mutex_);
    release_first(other_, mutex_);
    (void)read_still_locked_ok();
    mutex_.unlock();
  }

  void read_between_wrappers() {
    lock();
    (void)read_wrapped_ok();
    unlock();
  }

  void read_without_lock() { (void)read_unlocked_bad(); }

  void write(int value) {
    {
      std::lock_guard<std::mutex> lock(mutex_);
      x_ = value;
      w_ = value;
      z_ = value;
    }
    std::lock_guard<std::recursive_mutex> lock(recursive_);
    y_ = value;
  }

 protected:
  int read_recursive_ok() { return y_; }

  int read_still_locked_ok() { return x_; }

  int read_wrapped_ok() { return w_; }

  int read_unlocked_bad() { return z_; }

 private:
  static void release_first(std::mutex& first, std::mutex& keep) {
    (void)keep;
    first.unlock();
  }

  void lock() { mutex_.lock(); }

  void unlock() { mutex_.unlock(); }

  std::mutex mutex_;
  std::mutex other_;
  std::recursive_mutex recursive_;
  int w_ = 0;
  int x_ = 0;
  int y_ = 0;
  int z_ = 0;
};

using Lock = std::unique_lock<std::mutex>;

// Six locks at once: the count of locks really held overflows for good, so releasing the guards
// never shows the writer's mutex as gone.
class Saturation {
 public:
  void read() {
    mutex_.lock();
    {
      Lock a(a_);
      Lock b(b_);
      Lock c(c_);
      Lock d(d_);
      { Lock e(e_); }
      if (!d.owns_lock()) {
        wait_check_failed();
      }
    }
    (void)read_while_held_ok();
    mutex_.unlock();
  }

  void write(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 protected:
  int read_while_held_ok() { return value_; }

 private:
  std::mutex mutex_, a_, b_, c_, d_, e_;
  int value_ = 0;
};

struct GuardAction {
  virtual void run(Lock&) = 0;
};

static void observe_then_dispatch(Lock& guard, GuardAction& action) {
  const bool held = guard.owns_lock();
  action.run(guard);
  if (!held) {
    wait_check_failed();
  }
}

struct ConstAction {
  Lock* guard;
  void run() const { (void)guard->release(); }
};

static void release_element(const std::array<Lock*, 1>& storage) { (void)storage[0]->release(); }

// A guard whose address reaches anything outside the lock model may give up its mutex without
// unlocking it: a virtual call, an object holding it, a lambda, an array. Its queries prove
// nothing, and the mutex stays locked until unlocked by name.
class IndirectRelease {
 public:
  void read_after_virtual_call(GuardAction& action) {
    {
      Lock guard(mutex_);
      observe_then_dispatch(guard, action);
    }
    (void)read_after_virtual_ok();
    mutex_.unlock();
  }

  void read_after_const_call() {
    {
      Lock guard(mutex_, std::defer_lock);
      const ConstAction action{&guard};
      guard.lock();
      if (!guard.owns_lock()) {
        wait_check_failed();
      }
      action.run();
    }
    (void)read_after_const_ok();
    mutex_.unlock();
  }

  void read_after_lambda_call() {
    {
      Lock guard(mutex_, std::defer_lock);
      auto action = [&guard] { (void)guard.release(); };
      guard.lock();
      if (!guard.owns_lock()) {
        wait_check_failed();
      }
      action();
    }
    (void)read_after_lambda_ok();
    mutex_.unlock();
  }

  void read_after_container_call() {
    {
      Lock guard(mutex_, std::defer_lock);
      const std::array<Lock*, 1> storage{&guard};
      guard.lock();
      if (!guard.owns_lock()) {
        wait_check_failed();
      }
      release_element(storage);
    }
    (void)read_after_container_ok();
    mutex_.unlock();
  }

  void write(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    virtual_ = const_ = lambda_ = container_ = value;
  }

 protected:
  int read_after_virtual_ok() { return virtual_; }
  int read_after_const_ok() { return const_; }
  int read_after_lambda_ok() { return lambda_; }
  int read_after_container_ok() { return container_; }

 private:
  std::mutex mutex_;
  int virtual_ = 0, const_ = 0, lambda_ = 0, container_ = 0;
};

// The first iteration takes the mutex and skips the call, which the later ones make under it. The
// analysis does not follow [ready], so its first pass also calls with no lock held; a call keeps
// its credit unless no lock is held on every visit to it.
class LoopVisits {
 public:
  void read_on_second_iteration() {
    {
      Lock guard(other_);
      if (!guard.owns_lock()) {
        wait_check_failed();
      }
    }
    bool ready = false;
    for (int i = 0; i < 2; ++i) {
      if (!ready) {
        mutex_.lock();
        ready = true;
        continue;
      }
      (void)read_in_loop_ok();
    }
    mutex_.unlock();
  }

  void write(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 protected:
  int read_in_loop_ok() { return value_; }

 private:
  std::mutex mutex_, other_;
  int value_ = 0;
};

void external_lock(std::mutex& mutex);
void external_unlock(std::mutex& mutex);

// A mutex handed to an undefined function may be locked there, where the lock count never sees it
// and only a doubled query happens to cover it.
class UndefinedLock {
 public:
  void read_after_undefined_lock() {
    external_lock(mutex_);
    {
      Lock guard(other_);
      if (!guard.owns_lock()) {
        wait_check_failed();
      }
    }
    (void)read_while_held_ok();
    external_unlock(mutex_);
  }

  void write(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 protected:
  int read_while_held_ok() { return value_; }

 private:
  std::mutex mutex_, other_;
  int value_ = 0;
};


// A guard gives a lock back only if it provably holds one: a guard that never took its mutex gives
// back nothing when it goes, and the writer's mutex is still held.
class UnusedGuard {
 public:
  void read_after_unused_guard() {
    mutex_.lock();
    {
      Lock waited(other_);
      if (!waited.owns_lock()) {
        wait_check_failed();
      }
    }
    { Lock unused(spare_, std::defer_lock); }
    (void)read_while_held_ok();
    mutex_.unlock();
  }

  void write(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 protected:
  int read_while_held_ok() { return value_; }

 private:
  std::mutex mutex_, other_, spare_;
  int value_ = 0;
};

// A guard unlocked out of scope order loses its proof then, so its destructor gives no lock back a
// second time.
class OutOfOrder {
 public:
  void read_after_out_of_order_unlock() {
    mutex_.lock();
    {
      Lock first(first_);
      Lock second(second_);
      first.unlock();
      if (!second.owns_lock()) {
        wait_check_failed();
      }
    }
    (void)read_while_held_ok();
    mutex_.unlock();
  }

  void write(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 protected:
  int read_while_held_ok() { return value_; }

 private:
  std::mutex mutex_, first_, second_;
  int value_ = 0;
};

// Each path locks a guard of its own, and neither holds a lock at the call: the guards lose their
// proofs at the join, so their locks stay counted after they are gone and the helper keeps the
// credit, as on one unlocked path above.
class EitherGuard {
 public:
  void read_after_either_guard(bool flag) {
    {
      Lock first(first_);
      Lock second(second_);
      if (!first.owns_lock()) {
        wait_check_failed();
      }
      if (!second.owns_lock()) {
        wait_check_failed();
      }
    }
    {
      Lock left(left_, std::defer_lock);
      Lock right(right_, std::defer_lock);
      if (flag) {
        left.lock();
      } else {
        right.lock();
      }
    }
    (void)FN_read_after_either_guard_bad();
  }

  void write(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 protected:
  int FN_read_after_either_guard_bad() { return value_; }

 private:
  std::mutex mutex_, first_, second_, left_, right_;
  int value_ = 0;
};

} // namespace locked_callers
