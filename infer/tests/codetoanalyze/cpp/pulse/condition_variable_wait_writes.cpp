/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <chrono>
#include <condition_variable>
#include <memory>
#include <mutex>
#include <new>
#include <shared_mutex>
#include <string>

namespace condition_variable_wait_writes {

// While `cv.wait(lock, pred)` has released the lock, other threads may change
// what `pred` can reach, so the wait havocs that state as an unknown call
// would. Unless the procedure provably locked the mutex itself (through a
// unique_lock or shared_lock, the mutex's own lock(), a lock_guard or
// scoped_lock, or std::lock), a caller may hold it, and other threads may then
// also release what keeps the caller's objects alive.

struct Channel {
  std::mutex m;
  std::condition_variable cv;
  bool ready = false;
  int value = 0;

  int await_value() {
    std::unique_lock<std::mutex> lock(m);
    cv.wait(lock, [this] { return ready; });
    return value;
  }

  int await_then_consume() {
    std::unique_lock<std::mutex> lock(m);
    cv.wait(lock, [this] { return ready; });
    ready = false;
    return value;
  }

  int reset_then_await() {
    std::unique_lock<std::mutex> lock(m);
    ready = false;
    cv.wait(lock, [this] { return ready; });
    return value;
  }

  int await_value_with(std::unique_lock<std::mutex>& lock) {
    cv.wait(lock, [this] { return ready; });
    return value;
  }
};

// the parameter is only used to reach the object that waits; the wait releases
// only the lock that `await_value` took itself, so no caller can hold it, and
// whatever keeps the caller's owner alive still does during the wait
int await_through_shared_ptr_bad(std::shared_ptr<Channel> channel) {
  return channel->await_value();
}

int await_through_raw_pointer_bad(std::shared_ptr<Channel> channel) {
  Channel* c = channel.get();
  std::unique_lock<std::mutex> lock(c->m);
  c->cv.wait(lock, [c] { return c->ready; });
  return c->value;
}

// the procedure itself writes the pointee after the wait
int await_then_consume_ok(std::shared_ptr<Channel> channel) {
  return channel->await_then_consume();
}

// Known false positive: the procedure itself writes what the predicate reads
// before the wait, but the wait havocs the channel as an unknown call would,
// giving its fields fresh cells, and the write is forgotten.
int FP_reset_then_await_ok(std::shared_ptr<Channel> channel) {
  return channel->reset_then_await();
}

struct Job {
  int value = 42;

  // the caller locked `m` before the call
  int wait_ready(std::mutex& m, std::condition_variable& cv, bool& ready) {
    std::unique_lock<std::mutex> lock(m, std::adopt_lock);
    cv.wait(lock, [this, &ready] { return ready && value != 0; });
    return value;
  }
};

// The wait releases a lock that the caller holds. Another thread can then
// release the caller's owner of the job, and only the parameter keeps it alive
// until the wait returns.
int wait_owns_job_ok(std::shared_ptr<Job> job,
                     std::mutex& m,
                     std::condition_variable& cv,
                     bool& ready) {
  return job->wait_ready(m, cv, ready);
}

// same, with the caller's lock object
int wait_with_callers_lock_ok(std::shared_ptr<Channel> channel,
                              std::unique_lock<std::mutex>& lock) {
  return channel->await_value_with(lock);
}

struct Handoff {
  bool ready = false;
  int value = 42;

  // the lock first holds `own`, then is given a lock on `callers`, which the
  // caller holds
  int wait_reassigned(std::mutex& own,
                      std::mutex& callers,
                      std::condition_variable& cv) {
    std::unique_lock<std::mutex> lock(own);
    lock.unlock();
    lock = std::unique_lock<std::mutex>(callers, std::adopt_lock);
    cv.wait(lock, [this] { return ready; });
    return value;
  }

  // the lock on `own` is swapped with the caller's lock object
  int wait_swapped(std::mutex& own,
                   std::unique_lock<std::mutex>& callers,
                   std::condition_variable& cv) {
    std::unique_lock<std::mutex> mine(own);
    mine.swap(callers);
    cv.wait(mine, [this] { return ready; });
    int v = value;
    mine.swap(callers);
    return v;
  }

  // the lock that locked `own` is moved, and still holds `own`
  int wait_moved(std::mutex& own, std::condition_variable& cv) {
    std::unique_lock<std::mutex> first(own);
    std::unique_lock<std::mutex> lock(std::move(first));
    cv.wait(lock, [this] { return ready; });
    return value;
  }
};

// after a move assignment or a swap, the wait releases a lock that the caller
// holds, as in wait_owns_job_ok
int wait_reassigned_lock_ok(std::shared_ptr<Handoff> handoff,
                            std::mutex& own,
                            std::mutex& callers,
                            std::condition_variable& cv) {
  return handoff->wait_reassigned(own, callers, cv);
}

int wait_swapped_lock_ok(std::shared_ptr<Handoff> handoff,
                         std::mutex& own,
                         std::unique_lock<std::mutex>& callers,
                         std::condition_variable& cv) {
  return handoff->wait_swapped(own, callers, cv);
}

// a moved lock still holds the mutex that the procedure locked itself, as in
// await_through_shared_ptr_bad
int wait_moved_lock_bad(std::shared_ptr<Handoff> handoff,
                        std::mutex& own,
                        std::condition_variable& cv) {
  return handoff->wait_moved(own, cv);
}

struct Rebuilt {
  bool ready = false;
  int value = 42;

  // storage that held a lock on `own` is reused, in place, by a lock adopting
  // `callers`, which the caller holds
  int wait_reconstructed(std::mutex& own,
                         std::mutex& callers,
                         std::condition_variable& cv) {
    alignas(std::unique_lock<std::mutex>) unsigned char
        buf[sizeof(std::unique_lock<std::mutex>)];
    std::unique_lock<std::mutex>* l =
        new (buf) std::unique_lock<std::mutex>(own);
    l->~unique_lock();
    l = new (buf) std::unique_lock<std::mutex>(callers, std::adopt_lock);
    cv.wait(*l, [this] { return ready; });
    int v = value;
    l->release();
    return v;
  }

  union Slot {
    Slot() {}
    ~Slot() {}
    std::unique_lock<std::mutex> lk;
  };

  // same, through a union member
  int wait_union(std::mutex& own,
                 std::mutex& callers,
                 std::condition_variable& cv) {
    Slot s;
    new (&s.lk) std::unique_lock<std::mutex>(own);
    s.lk.~unique_lock();
    new (&s.lk) std::unique_lock<std::mutex>(callers, std::adopt_lock);
    cv.wait(s.lk, [this] { return ready; });
    int v = value;
    s.lk.release();
    return v;
  }

  // same, reusing the storage without destroying the unlocked lock first
  int wait_reused(std::mutex& own,
                  std::mutex& callers,
                  std::condition_variable& cv) {
    alignas(std::unique_lock<std::mutex>) unsigned char
        buf[sizeof(std::unique_lock<std::mutex>)];
    std::unique_lock<std::mutex>* l =
        new (buf) std::unique_lock<std::mutex>(own);
    l->unlock();
    l = new (buf) std::unique_lock<std::mutex>(callers, std::adopt_lock);
    cv.wait(*l, [this] { return ready; });
    int v = value;
    l->release();
    return v;
  }
};

// the wait releases a lock that the caller holds, built where a lock on `own`
// was before
int wait_reconstructed_ok(std::shared_ptr<Rebuilt> rebuilt,
                          std::mutex& own,
                          std::mutex& callers,
                          std::condition_variable& cv) {
  return rebuilt->wait_reconstructed(own, callers, cv);
}

int wait_union_ok(std::shared_ptr<Rebuilt> rebuilt,
                  std::mutex& own,
                  std::mutex& callers,
                  std::condition_variable& cv) {
  return rebuilt->wait_union(own, callers, cv);
}

int wait_reused_ok(std::shared_ptr<Rebuilt> rebuilt,
                   std::mutex& own,
                   std::mutex& callers,
                   std::condition_variable& cv) {
  return rebuilt->wait_reused(own, callers, cv);
}

struct Taken {
  std::mutex m;
  std::mutex m2;
  std::condition_variable cv;
  std::condition_variable_any cva;
  bool ready = false;
  int value = 42;

  int await_deferred() {
    std::unique_lock<std::mutex> lock(m, std::defer_lock);
    lock.lock();
    cv.wait(lock, [this] { return ready; });
    return value;
  }

  int await_tried() {
    std::unique_lock<std::mutex> lock(m, std::try_to_lock);
    if (!lock.owns_lock()) {
      return -1;
    }
    cv.wait(lock, [this] { return ready; });
    return value;
  }

  int await_deferred_tried() {
    std::unique_lock<std::mutex> lock(m, std::defer_lock);
    if (!lock.try_lock()) {
      return -1;
    }
    cv.wait(lock, [this] { return ready; });
    return value;
  }

  // the lock owns nothing after unlock()
  int owns_nothing_after_unlock_ok() {
    std::unique_lock<std::mutex> lock(m);
    lock.unlock();
    if (lock.owns_lock()) {
      int* p = nullptr;
      return *p;
    }
    return 0;
  }

  void wait_on(std::unique_lock<std::mutex>& lock) {
    cv.wait(lock, [this] { return ready; });
  }

  int await_via_helper() {
    std::unique_lock<std::mutex> lock(m);
    wait_on(lock);
    return value;
  }

  void lock_and_wait(std::unique_lock<std::mutex>& lock) {
    lock.lock();
    cv.wait(lock, [this] { return ready; });
  }

  int await_locked_by_helper() {
    std::unique_lock<std::mutex> lock(m, std::defer_lock);
    lock_and_wait(lock);
    return value;
  }

  int await_after_std_lock() {
    std::unique_lock<std::mutex> a(m, std::defer_lock);
    std::unique_lock<std::mutex> b(m2, std::defer_lock);
    std::lock(a, b);
    cv.wait(a, [this] { return ready; });
    return value;
  }

  int await_released_then_adopted() {
    std::unique_lock<std::mutex> a(m);
    std::mutex* p = a.release();
    std::unique_lock<std::mutex> b(*p, std::adopt_lock);
    cv.wait(b, [this] { return ready; });
    return value;
  }

  // unlocking a lock that adopted the caller's mutex and locking it again
  // gives the caller's mutex back to the lock, which the wait then releases
  int relock_adopted(std::mutex& callers) {
    std::unique_lock<std::mutex> lock(callers, std::adopt_lock);
    lock.unlock();
    lock.lock();
    cv.wait(lock, [this] { return ready; });
    return value;
  }

  // unlocking the caller's mutex and locking it again, through the mutex or a
  // new unique_lock, gives the caller's mutex back to the procedure, which the
  // wait then releases
  int relock_callers_mutex(std::mutex& callers) {
    callers.unlock();
    callers.lock();
    cva.wait(callers, [this] { return ready; });
    return value;
  }

  int reacquire_after_adopted_unlock(std::mutex& callers) {
    std::unique_lock<std::mutex> adopted(callers, std::adopt_lock);
    adopted.unlock();
    std::unique_lock<std::mutex> lock(callers);
    cv.wait(lock, [this] { return ready; });
    return value;
  }

  int await_any_callers(std::mutex& callers) {
    cva.wait(callers, [this] { return ready; });
    return value;
  }

  int await_for_callers(std::unique_lock<std::mutex>& callers) {
    cv.wait_for(
        callers, std::chrono::milliseconds(10), [this] { return ready; });
    return value;
  }

  int await_locked_then_adopted() {
    m.lock();
    std::unique_lock<std::mutex> lock(m, std::adopt_lock);
    cv.wait(lock, [this] { return ready; });
    return value;
  }

  int await_any_guarded() {
    std::lock_guard<std::mutex> guard(m);
    cva.wait(m, [this] { return ready; });
    return value;
  }

#if __cplusplus >= 201703L
  int await_any_scoped() {
    std::scoped_lock guard(m);
    cva.wait(m, [this] { return ready; });
    return value;
  }
#endif

  void ensure_locked(std::unique_lock<std::mutex>& lock) {
    if (!lock.owns_lock()) {
      lock.lock();
    }
  }

  int await_ensured() {
    std::unique_lock<std::mutex> lock(m);
    ensure_locked(lock);
    cv.wait(lock, [this] { return ready; });
    return value;
  }

  int await_deferred_ensured() {
    std::unique_lock<std::mutex> lock(m, std::defer_lock);
    ensure_locked(lock);
    cv.wait(lock, [this] { return ready; });
    return value;
  }

  void wait_locked(std::unique_lock<std::mutex>& lock) {
    if (!lock) {
      lock.lock();
    }
    cv.wait(lock, [this] { return ready; });
  }

  int await_deferred_wait_locked() {
    std::unique_lock<std::mutex> lock(m, std::defer_lock);
    wait_locked(lock);
    return value;
  }

  int await_after_unknown_touch() {
    std::unique_lock<std::mutex> lock(m);
    touch_lock(lock);
    cv.wait(lock, [this] { return ready; });
    return value;
  }

  static void touch_lock(std::unique_lock<std::mutex>& lock);

  int await_returned_by_unknown() {
    std::unique_lock<std::mutex> lock = make_lock(m);
    cv.wait(lock, [this] { return ready; });
    return value;
  }

  static std::unique_lock<std::mutex> make_lock(std::mutex& m);

  void unlock_twice(std::unique_lock<std::mutex>& lock) {
    lock.unlock();
    lock.unlock();
  }

  void lock_again(std::unique_lock<std::mutex>& lock) { lock.lock(); }

  int await_after_unowned_unlock() {
    std::unique_lock<std::mutex> lock(m);
    unlock_twice(lock);
    lock_again(lock);
    cv.wait(lock, [this] { return ready; });
    return value;
  }
};

// the procedure locks the mutex itself through its unique_lock: after
// defer_lock with lock() or a successful try_lock(), after a successful
// try_to_lock, or in a helper that locks or waits on the lock it is given
int await_deferred_bad(std::shared_ptr<Taken> taken) {
  return taken->await_deferred();
}

int await_locked_by_helper_bad(std::shared_ptr<Taken> taken) {
  return taken->await_locked_by_helper();
}

int await_deferred_tried_bad(std::shared_ptr<Taken> taken) {
  return taken->await_deferred_tried();
}

int await_tried_bad(std::shared_ptr<Taken> taken) {
  return taken->await_tried();
}

int await_via_helper_bad(std::shared_ptr<Taken> taken) {
  return taken->await_via_helper();
}

// the wait releases a mutex that the caller holds
int relock_adopted_ok(std::shared_ptr<Taken> taken, std::mutex& callers) {
  return taken->relock_adopted(callers);
}

int relock_callers_mutex_ok(std::shared_ptr<Taken> taken, std::mutex& callers) {
  return taken->relock_callers_mutex(callers);
}

int reacquire_after_adopted_unlock_ok(std::shared_ptr<Taken> taken,
                                      std::mutex& callers) {
  return taken->reacquire_after_adopted_unlock(callers);
}

int any_on_callers_mutex_ok(std::shared_ptr<Taken> taken, std::mutex& callers) {
  return taken->await_any_callers(callers);
}

int wait_for_on_callers_lock_ok(std::shared_ptr<Taken> taken,
                                std::unique_lock<std::mutex>& callers) {
  return taken->await_for_callers(callers);
}

int capture_raw_pointer_ok(std::shared_ptr<Taken> taken,
                           std::unique_lock<std::mutex>& callers) {
  Taken* t = taken.get();
  t->cv.wait(callers, [t] { return t->ready; });
  return t->value;
}

// the procedure locks the mutex itself without a locking unique_lock: through
// the mutex before adopt_lock, through a lock_guard or a scoped_lock, through
// std::lock, or before adopting the mutex that a unique_lock released
int await_locked_then_adopted_bad(std::shared_ptr<Taken> taken) {
  return taken->await_locked_then_adopted();
}

int await_lock_guard_any_bad(std::shared_ptr<Taken> taken) {
  return taken->await_any_guarded();
}

#if __cplusplus >= 201703L
int await_scoped_lock_any_bad(std::shared_ptr<Taken> taken) {
  return taken->await_any_scoped();
}
#endif

int await_after_std_lock_bad(std::shared_ptr<Taken> taken) {
  return taken->await_after_std_lock();
}

int await_released_then_adopted_bad(std::shared_ptr<Taken> taken) {
  return taken->await_released_then_adopted();
}

// the helper that the lock is given tests owns_lock() or operator bool before
// it locks the lock (or waits on it)
int await_ensured_bad(std::shared_ptr<Taken> taken) {
  return taken->await_ensured();
}

int await_deferred_ensured_bad(std::shared_ptr<Taken> taken) {
  return taken->await_deferred_ensured();
}

int await_deferred_wait_locked_bad(std::shared_ptr<Taken> taken) {
  return taken->await_deferred_wait_locked();
}

// Known false negatives: a function without a body that the lock is passed to
// or returned by may give the lock a mutex that a caller holds, so the wait
// counts as one on such a mutex.
int FN_await_after_unknown_touch_bad(std::shared_ptr<Taken> taken) {
  return taken->await_after_unknown_touch();
}

int FN_await_returned_by_unknown_bad(std::shared_ptr<Taken> taken) {
  return taken->await_returned_by_unknown();
}

// Known false negative: the wait is reached only after unlock() of a lock that
// owns nothing, which throws, and the lock state there is not proven acquired.
int FN_await_after_unowned_unlock_bad(std::shared_ptr<Taken> taken) {
  return taken->await_after_unowned_unlock();
}

#if __cplusplus >= 201703L
struct SharedState {
  std::shared_mutex sm;
  std::condition_variable_any cva;
  bool ready = false;
  int value = 0;

  int await_shared() {
    std::shared_lock<std::shared_mutex> lock(sm);
    cva.wait(lock, [this] { return ready; });
    return value;
  }

  int await_shared_deferred() {
    std::shared_lock<std::shared_mutex> lock(sm, std::defer_lock);
    lock.lock();
    cva.wait(lock, [this] { return ready; });
    return value;
  }

  int await_shared_adopted() {
    sm.lock_shared();
    std::shared_lock<std::shared_mutex> lock(sm, std::adopt_lock);
    cva.wait(lock, [this] { return ready; });
    return value;
  }

  int await_shared_callers(std::shared_lock<std::shared_mutex>& callers) {
    cva.wait(callers, [this] { return ready; });
    return value;
  }

  int await_adopted_callers(std::shared_mutex& callers) {
    std::shared_lock<std::shared_mutex> lock(callers, std::adopt_lock);
    cva.wait(lock, [this] { return ready; });
    return value;
  }
};

// the procedure locks the shared mutex itself, in shared mode, which no caller
// can then hold in any mode
int await_shared_lock_bad(std::shared_ptr<SharedState> state) {
  return state->await_shared();
}

int await_deferred_shared_lock_bad(std::shared_ptr<SharedState> state) {
  return state->await_shared_deferred();
}

int await_adopted_shared_lock_bad(std::shared_ptr<SharedState> state) {
  return state->await_shared_adopted();
}

// the wait releases a shared hold that the caller has
int wait_on_callers_shared_lock_ok(
    std::shared_ptr<SharedState> state,
    std::shared_lock<std::shared_mutex>& callers) {
  return state->await_shared_callers(callers);
}

int wait_adopting_callers_shared_mutex_ok(std::shared_ptr<SharedState> state,
                                          std::shared_mutex& callers) {
  return state->await_adopted_callers(callers);
}
#endif

// a lockable that the standard library does not define, whose members have no
// body here
struct Spin {
  void lock();
  void unlock();
};

// one whose members have a body
struct Lockable {
  std::mutex inner;
  void lock() { inner.lock(); }
  void unlock() { inner.unlock(); }
};

// a lock object that the standard library does not define: its constructor
// locks the lockable, unless given adopt_lock
struct Holder {
  Lockable& lockable;
  explicit Holder(Lockable& l) : lockable(l) { lockable.lock(); }
  Holder(Lockable& l, std::adopt_lock_t) : lockable(l) {}
  void lock() { lockable.lock(); }
  void unlock() { lockable.unlock(); }
};

// a guard whose constructor has no body here
struct OpaqueGuard {
  explicit OpaqueGuard(Spin& s);
};

struct UserLocks {
  Spin spin;
  Lockable lockable;
  std::condition_variable_any cva;
  bool ready = false;
  int value = 0;

  int await_spin_guarded() {
    std::lock_guard<Spin> guard(spin);
    cva.wait(spin, [this] { return ready; });
    return value;
  }

  int await_spin_locked() {
    spin.lock();
    cva.wait(spin, [this] { return ready; });
    return value;
  }

  int await_lockable_locked() {
    lockable.lock();
    cva.wait(lockable, [this] { return ready; });
    return value;
  }

  int await_held() {
    Holder holder(lockable);
    cva.wait(holder, [this] { return ready; });
    return value;
  }

  int await_spin_callers(Spin& callers) {
    cva.wait(callers, [this] { return ready; });
    return value;
  }

  int await_holder_callers(Holder& callers) {
    cva.wait(callers, [this] { return ready; });
    return value;
  }

  int await_relocked_callers(Spin& callers) {
    callers.unlock();
    callers.lock();
    cva.wait(callers, [this] { return ready; });
    return value;
  }

  int await_held_callers(Lockable& callers) {
    Holder holder(callers, std::adopt_lock);
    cva.wait(holder, [this] { return ready; });
    return value;
  }

  int await_after_unknown_guard() {
    OpaqueGuard guard(spin);
    cva.wait(spin, [this] { return ready; });
    return value;
  }
};

// the procedure locks a lockable of its own: through a guard, through its
// lock() with or without a body, or through a lock object that it creates
int await_spin_guarded_bad(std::shared_ptr<UserLocks> locks) {
  return locks->await_spin_guarded();
}

int await_spin_locked_bad(std::shared_ptr<UserLocks> locks) {
  return locks->await_spin_locked();
}

int await_lockable_locked_bad(std::shared_ptr<UserLocks> locks) {
  return locks->await_lockable_locked();
}

int await_held_bad(std::shared_ptr<UserLocks> locks) {
  return locks->await_held();
}

// the wait releases a lockable, or a lock object, that the caller holds
int wait_on_callers_spin_ok(std::shared_ptr<UserLocks> locks, Spin& callers) {
  return locks->await_spin_callers(callers);
}

int wait_on_callers_holder_ok(std::shared_ptr<UserLocks> locks,
                              Holder& callers) {
  return locks->await_holder_callers(callers);
}

// Known false positives: the wait releases the caller's hold, but the
// procedure unlocked and locked again a lockable that the standard library
// does not define, or created a lock object that adopted the caller's hold, and
// the analysis does not see that the hold may be the caller's.
int FP_wait_on_relocked_callers_spin_ok(std::shared_ptr<UserLocks> locks,
                                        Spin& callers) {
  return locks->await_relocked_callers(callers);
}

int FP_wait_on_adopting_holder_ok(std::shared_ptr<UserLocks> locks,
                                  Lockable& callers) {
  return locks->await_held_callers(callers);
}

// Known false negative: as for the unique_lock above, a function without a
// body that a lockable of the object is given may leave it as it was, held by
// a caller, so the wait counts as one on a lockable that a caller may hold.
int FN_await_after_unknown_guard_bad(std::shared_ptr<UserLocks> locks) {
  return locks->await_after_unknown_guard();
}

void unlock_lock(std::unique_lock<std::mutex>& lock) { lock.unlock(); }

// the helper unlocked the lock, so it owns nothing
int null_after_helper_unlock_bad(std::mutex& m) {
  std::unique_lock<std::mutex> lock(m);
  unlock_lock(lock);
  if (!lock.owns_lock()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

#if __cplusplus >= 201703L
void unlock_shared_lock(std::shared_lock<std::shared_mutex>& lock) {
  lock.unlock();
}

// owns_lock() of a shared_lock follows its constructor, lock() and unlock() too
int null_after_helper_shared_unlock_bad(std::shared_mutex& sm) {
  std::shared_lock<std::shared_mutex> lock(sm);
  unlock_shared_lock(lock);
  if (!lock.owns_lock()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int no_null_while_shared_locked_ok(std::shared_mutex& sm) {
  std::shared_lock<std::shared_mutex> lock(sm);
  if (!lock.owns_lock()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}
#endif

struct Box {
  int v = 1;
};

// the parameter is reassigned, as the helper unlocked the lock
int param_reassigned_after_helper_unlock_ok(std::shared_ptr<Box> box,
                                            std::mutex& m) {
  std::unique_lock<std::mutex> lock(m);
  unlock_lock(lock);
  if (!lock.owns_lock()) {
    box = std::make_shared<Box>();
  }
  return box->v;
}

struct WithLock {
  std::mutex m;
  std::unique_lock<std::mutex> lock{m, std::defer_lock};
  int v = 1;
};

// locking and unlocking the object's lock does not modify the object
int relock_member_bad(std::shared_ptr<WithLock> w) {
  w->lock.lock();
  int v = w->v;
  w->lock.unlock();
  return v;
}

void wait_for_flag(std::mutex& m, std::condition_variable& cv, bool* flag) {
  std::unique_lock<std::mutex> lock(m);
  cv.wait(lock, [flag] { return *flag; });
}

// callers still see the value that another thread stored during the wait
int call_wait_for_flag_ok(std::mutex& m, std::condition_variable& cv) {
  bool flag = false;
  wait_for_flag(m, cv, &flag);
  if (!flag) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

void wait_then_clear_flag(std::mutex& m,
                          std::condition_variable& cv,
                          bool* flag) {
  std::unique_lock<std::mutex> lock(m);
  cv.wait(lock, [flag] { return *flag; });
  *flag = false;
}

// the write that the waiting procedure does after the wait reaches callers
int call_wait_then_clear_flag_bad(std::mutex& m, std::condition_variable& cv) {
  bool flag = false;
  wait_then_clear_flag(m, cv, &flag);
  if (!flag) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct Message {
  bool ready;
  std::string text;
};

void consume(const Message& msg);

// the copy keeps the message from before the wait, which other threads may
// change
void copy_before_wait_ok(std::mutex& m,
                         std::condition_variable& cv,
                         Message* msg) {
  std::unique_lock<std::mutex> lock(m);
  Message before = *msg;
  cv.wait(lock, [msg] { return msg->ready; });
  consume(before);
}

void copy_without_wait_bad(Message* msg) {
  Message before = *msg;
  consume(before);
}

// Known false negative: a pointer to a field taken before the wait no longer
// aliases the field after it, as the wait havocs the object as an unknown call
// would, giving its fields fresh cells. The null stored through the alias is
// missed.
struct FieldAlias {
  int* slot;
  bool ready;

  int FN_null_through_alias_after_wait_bad(std::mutex& m,
                                           std::condition_variable& cv) {
    std::unique_lock<std::mutex> lock(m);
    int** alias = &slot;
    ready = false;
    cv.wait(lock, [this] { return ready; });
    *alias = nullptr;
    return *slot;
  }
};

} // namespace condition_variable_wait_writes
