/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <chrono>
#include <condition_variable>
#include <functional>
#include <mutex>
#include <shared_mutex>
#include <thread>
#include <utility>

// A protected helper is credited with its callers' lock only at the calls where one of the
// caller's guards holds it. A wait on a unique_lock checks owns_lock(), which reads as a try-lock,
// so after such a wait the lock count stayed positive past the end of the guard's scope and a
// helper called there was credited.
namespace guard_scope_credit {

[[noreturn]] void die();

// Stands for a condition-variable wait: it receives the guard and checks that the guard owns its
// lock, as libc++'s waits do.
inline void wait_like(std::unique_lock<std::mutex>& lock) {
  if (!lock.owns_lock()) {
    die();
  }
}

inline void lock_or_die(std::mutex& mutex) { mutex.lock(); }

inline void unlock_like(std::unique_lock<std::mutex>& lock) { lock.unlock(); }

bool owns_by_const_ref(const std::unique_lock<std::mutex>& lock);

// defined elsewhere: nothing is known of what they do with the guard
void observe_elsewhere(std::unique_lock<std::mutex>& lock);
void unlock_elsewhere(std::unique_lock<std::mutex>& lock);

inline void lock_guard_ref(std::unique_lock<std::mutex>& lock) { lock.lock(); }

inline void check_and_unlock(std::unique_lock<std::mutex>& lock) {
  wait_like(lock);
  lock.unlock();
}

// takes and gives back the lock, but its count says it is still held
inline void lock_and_wait(std::mutex& mutex) {
  std::unique_lock<std::mutex> lock(mutex);
  wait_like(lock);
}

inline std::unique_lock<std::mutex>& identity(std::unique_lock<std::mutex>& lock) { return lock; }

inline void retarget(std::unique_lock<std::mutex>*& slot, std::unique_lock<std::mutex>& target) {
  slot = &target;
}

inline void lock_second(std::unique_lock<std::mutex>&, std::unique_lock<std::mutex>& other) {
  other.lock();
}

struct GuardSlot {
  std::unique_lock<std::mutex> guard;
};

inline void lock_slot(std::unique_lock<std::mutex>&, GuardSlot& slot) { slot.guard.lock(); }

[[noreturn]] inline void throws() { throw 1; }

// The helper's only caller is a thread loop that calls it after the guard's scope has closed.
class AfterWaitScope {
 public:
  void start() {
    thread_ = std::thread([this]() {
      while (true) {
        {
          std::unique_lock<std::mutex> lock(mutex_);
          wait_like(lock);
        }
        if (ready_bad()) {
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
  bool ready_bad() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
  std::thread thread_;
};

// The true-positive control: the same loop without the wait.
class AfterScope {
 public:
  void start() {
    thread_ = std::thread([this]() {
      while (true) {
        {
          std::unique_lock<std::mutex> lock(mutex_);
          (void)0;
        }
        if (ready_bad()) {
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
  bool ready_bad() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
  std::thread thread_;
};

// The call is inside the guard's scope, after the wait.
class InsideWaitScope {
 public:
  void start() {
    thread_ = std::thread([this]() {
      while (true) {
        std::unique_lock<std::mutex> lock(mutex_);
        wait_like(lock);
        if (ready_ok()) {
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
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
  std::thread thread_;
};

// A caller that takes the lock through a helper and constructs no guard keeps its lock count.
class LockWrapper {
 public:
  bool poll() {
    lock_or_die(mutex_);
    bool ready = ready_ok();
    mutex_.unlock();
    return ready;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
};

// The end of an inner guard's scope does not end the outer one.
class NestedScopes {
 public:
  bool poll() {
    std::lock_guard<std::mutex> outer(mutex_);
    bool ready;
    {
      std::lock_guard<std::mutex> inner(other_);
      ready = ready_ok();
    }
    return ready && ready_ok();
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// A guard built with std::adopt_lock holds the lock the thread already took, here in a caller
// that also has an ordinary guard.
class AdoptedLock {
 public:
  bool poll() {
    {
      std::lock_guard<std::mutex> lock(other_);
      ++polls_;
    }
    mutex_.lock();
    std::lock_guard<std::mutex> adopted(mutex_, std::adopt_lock);
    return ready_ok();
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  int polls_ = 0;
  bool ready_ = false;
};

// The branch that gives the lock back does not return, so the call still holds it.
class UnlockThenDie {
 public:
  bool poll(bool ok) {
    std::unique_lock<std::mutex> lock(mutex_);
    wait_like(lock);
    if (!ok) {
      lock.unlock();
      die();
    }
    return ready_ok();
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
};

// The guard is moved into another one, which holds the lock at the call.
class MovedGuard {
 public:
  bool poll() {
    std::unique_lock<std::mutex> lock(mutex_);
    wait_like(lock);
    std::unique_lock<std::mutex> moved(std::move(lock));
    return ready_ok();
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
};

// A caller with a guard elsewhere that takes the lock with a raw lock() at the call.
class GuardElsewhereRawLock {
 public:
  bool poll() {
    {
      std::lock_guard<std::mutex> lock(other_);
      ++polls_;
    }
    mutex_.lock();
    bool ready = ready_ok();
    mutex_.unlock();
    return ready;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  int polls_ = 0;
  bool ready_ = false;
};

// The same, with the lock taken through a helper.
class GuardElsewhereLockWrapper {
 public:
  bool poll() {
    {
      std::lock_guard<std::mutex> lock(other_);
      ++polls_;
    }
    lock_or_die(mutex_);
    bool ready = ready_ok();
    mutex_.unlock();
    return ready;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  int polls_ = 0;
  bool ready_ = false;
};

// The raw lock is given back before the call.
class GuardElsewhereRawUnlocked {
 public:
  bool poll() {
    {
      std::unique_lock<std::mutex> lock(other_);
      wait_like(lock);
    }
    mutex_.lock();
    mutex_.unlock();
    return ready_bad();
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_bad() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// The guard is unlocked before the call, inside its scope.
class UnlockedInScope {
 public:
  bool poll() {
    std::unique_lock<std::mutex> lock(mutex_);
    wait_like(lock);
    lock.unlock();
    return ready_bad();
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_bad() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
};

// The guard the lock was moved into is unlocked before the call; the moved-from one holds nothing.
class MovedGuardUnlocked {
 public:
  bool poll() {
    std::unique_lock<std::mutex> lock(mutex_);
    wait_like(lock);
    std::unique_lock<std::mutex> moved(std::move(lock));
    moved.unlock();
    return ready_bad();
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_bad() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
};

// One call inside the guard's scope and one after it: the second spoils the credit.
class InsideAndAfterScope {
 public:
  bool poll() {
    bool ready;
    {
      std::unique_lock<std::mutex> lock(mutex_);
      wait_like(lock);
      ready = ready_bad();
    }
    return ready || ready_bad();
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_bad() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
};

// Either branch locks the same mutex, through one of two guards.
class AlternateGuards {
 public:
  bool poll(bool choose) {
    {
      std::lock_guard<std::mutex> lock(other_);
    }
    std::unique_lock<std::mutex> a(mutex_, std::defer_lock);
    std::unique_lock<std::mutex> b(mutex_, std::defer_lock);
    if (choose) {
      a.lock();
    } else {
      b.lock();
    }
    return ready_ok();
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// The failure branch of try_lock() returns before the call.
class TryLockGuard {
 public:
  bool poll(bool choose) {
    {
      std::lock_guard<std::mutex> lock(other_);
    }
    std::unique_lock<std::mutex> lock(mutex_, std::defer_lock);
    if (!lock.try_lock()) {
      return false;
    }
    return ready_ok();
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// The second call is on a fresh local object and passes out nothing of this one.
class OwnedLocalCall {
 public:
  bool poll(bool choose) {
    bool ready;
    {
      std::lock_guard<std::mutex> lock(mutex_);
      ready = ready_ok();
    }
    OwnedLocalCall local;
    return local.ready_ok() || ready || choose;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// The lock is moved into a guard that outlives the one that took it.
class MoveAssign {
 public:
  bool poll(bool choose) {
    std::unique_lock<std::mutex> moved;
    {
      std::unique_lock<std::mutex> lock(mutex_);
      wait_like(lock);
      moved = std::move(lock);
    }
    return ready_ok() || choose;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// One call under a guard, the other under a raw lock() of the same mutex.
class RawLockMixedCalls {
 public:
  bool poll(bool choose) {
    bool first;
    {
      std::lock_guard<std::mutex> lock(mutex_);
      first = ready_ok();
    }
    mutex_.lock();
    bool second = ready_ok();
    mutex_.unlock();
    return first && second && choose;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

class ScopedTwoLocks {
 public:
  bool poll(bool choose) {
    std::scoped_lock lock(mutex_, other_);
    return ready_ok() || choose;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

class StdLockGuards {
 public:
  bool poll(bool choose) {
    {
      std::lock_guard<std::mutex> lock(other_);
    }
    std::unique_lock<std::mutex> a(mutex_, std::defer_lock);
    std::unique_lock<std::mutex> b(other_, std::defer_lock);
    std::lock(a, b);
    return ready_ok() || choose;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

class Relock {
 public:
  bool poll(bool choose) {
    std::unique_lock<std::mutex> lock(mutex_);
    lock.unlock();
    lock.lock();
    return ready_ok() || choose;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

class CaughtThrow {
 public:
  bool poll(bool choose) {
    try {
      std::unique_lock<std::mutex> lock(mutex_);
      wait_like(lock);
      if (choose) {
        throws();
      }
      return ready_ok();
    } catch (int) {
      return false;
    }
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// The guard is locked after construction, queried, and unlocked before the call.
class DeferredGuardUnlock {
 public:
  bool poll(bool choose) {
    std::unique_lock<std::mutex> lock(mutex_, std::defer_lock);
    lock.lock();
    wait_like(lock);
    lock.unlock();
    return ready_bad() || choose;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_bad() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// The guard is unlocked through a reference to it.
class AliasUnlock {
 public:
  bool poll(bool choose) {
    std::unique_lock<std::mutex> lock(mutex_);
    wait_like(lock);
    auto& alias = lock;
    alias.unlock();
    return ready_bad() || choose;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_bad() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// FN: the guard is unlocked by a callee it is passed to. What a callee does to a guard is not
// followed, so the guard may still hold its lock and the credit stays as it was.
class WrapperUnlock {
 public:
  bool poll(bool choose) {
    std::unique_lock<std::mutex> lock(mutex_);
    wait_like(lock);
    unlock_like(lock);
    return FN_ready_bad() || choose;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool FN_ready_bad() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// FN: the guard lets go of the mutex, which is then unlocked through the pointer release()
// returns. The released mutex is still taken to be held.
class GuardRelease {
 public:
  bool poll(bool choose) {
    std::unique_lock<std::mutex> lock(mutex_);
    wait_like(lock);
    std::mutex* mutex = lock.release();
    mutex->unlock();
    return FN_ready_bad() || choose;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool FN_ready_bad() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// An empty guard is moved over the one holding the lock.
class MoveReplace {
 public:
  bool poll(bool choose) {
    std::unique_lock<std::mutex> lock(mutex_);
    wait_like(lock);
    lock = std::unique_lock<std::mutex>{};
    return ready_bad() || choose;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_bad() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// A condition-variable wait returns with the lock held, so a call after it in the scope holds it.
class ConditionWaitInScope {
 public:
  bool poll() {
    std::unique_lock<std::mutex> lock(mutex_);
    cv_.wait(lock);
    return ready_ok();
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::condition_variable cv_;
  bool ready_ = false;
};

// A thread loop that waits on a condition variable in the guard's scope and calls the helper
// after the scope.
class AfterConditionWait {
 public:
  void start() {
    thread_ = std::thread([this]() {
      while (true) {
        {
          std::unique_lock<std::mutex> lock(mutex_);
          cv_.wait_for(lock, std::chrono::milliseconds(10));
        }
        if (ready_bad()) {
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
  bool ready_bad() { return ready_; }

 private:
  std::mutex mutex_;
  std::condition_variable cv_;
  bool ready_ = false;
  std::thread thread_;
};

// Reading a guard through const methods or a const reference leaves it holding its lock.
class GuardConstUse {
 public:
  bool poll() {
    std::unique_lock<std::mutex> lock(mutex_);
    if (lock.mutex() == nullptr || !static_cast<bool>(lock) || !owns_by_const_ref(lock)) {
      return false;
    }
    return ready_ok();
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
};

// An ownership query saved before the unlock says nothing about the call after it.
class SavedOwns {
 public:
  bool poll(bool choose) {
    std::unique_lock<std::mutex> lock(mutex_);
    wait_like(lock);
    const bool owned = lock.owns_lock();
    lock.unlock();
    if (!owned) {
      return false;
    }
    return ready_bad() || choose;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_bad() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// FN: a try-lock outcome kept in a local and tested again after the unlock. Where an outcome
// goes is not followed beyond the branch on it, so the caller keeps its credit.
class SavedTry {
 public:
  bool poll(bool choose) {
    std::unique_lock<std::mutex> lock(mutex_, std::defer_lock);
    const bool took = lock.try_lock();
    if (!took) {
      return false;
    }
    wait_like(lock);
    lock.unlock();
    if (!took) {
      return false;
    }
    return FN_ready_bad() || choose;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool FN_ready_bad() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// A saved query tested inside a loop after the unlock.
class SavedInLoop {
 public:
  bool poll(bool choose) {
    std::unique_lock<std::mutex> lock(mutex_);
    wait_like(lock);
    const bool owned = lock.owns_lock();
    lock.unlock();
    for (int i = 0; i < 3; i++) {
      if (owned && ready_bad()) {
        return true;
      }
    }
    return choose;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_bad() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// A deferred guard locked by a callee it is passed to holds its lock.
class GuardRefAcquires {
 public:
  bool poll(bool choose) {
    std::unique_lock<std::mutex> lock(mutex_, std::defer_lock);
    lock_guard_ref(lock);
    return ready_ok() || choose;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// A guard passed to a function defined elsewhere may still hold its lock.
class ObservedElsewhere {
 public:
  bool poll(bool choose) {
    std::unique_lock<std::mutex> lock(mutex_);
    observe_elsewhere(lock);
    return ready_ok() || choose;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// FN: the function defined elsewhere does unlock the guard, which is not followed.
class UnlockedElsewhere {
 public:
  bool poll(bool choose) {
    std::unique_lock<std::mutex> lock(mutex_);
    wait_like(lock);
    unlock_elsewhere(lock);
    return FN_ready_bad() || choose;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool FN_ready_bad() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// FN: a helper that queries the guard and then unlocks it.
class CheckedAndUnlocked {
 public:
  bool poll(bool choose) {
    std::unique_lock<std::mutex> lock(mutex_);
    wait_like(lock);
    check_and_unlock(lock);
    return FN_ready_bad() || choose;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool FN_ready_bad() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// After a swap the lock is held by the other guard.
class MemberSwap {
 public:
  bool poll(bool choose) {
    std::unique_lock<std::mutex> a(mutex_);
    std::unique_lock<std::mutex> b;
    a.swap(b);
    return ready_ok() || choose;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

class StdSwap {
 public:
  bool poll(bool choose) {
    std::unique_lock<std::mutex> a(mutex_);
    std::unique_lock<std::mutex> b;
    std::swap(a, b);
    return ready_ok() || choose;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// Both guards are gone, whichever held the lock.
class SwappedThenGone {
 public:
  bool poll(bool choose) {
    {
      std::unique_lock<std::mutex> a(mutex_);
      std::unique_lock<std::mutex> b;
      a.swap(b);
    }
    return ready_bad() || choose;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_bad() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// release() lets go of the mutex without unlocking it.
class ReleasedStillLocked {
 public:
  bool poll(bool choose) {
    std::unique_lock<std::mutex> lock(mutex_);
    wait_like(lock);
    std::mutex* mutex = lock.release();
    bool ready = ready_ok();
    mutex->unlock();
    return ready || choose;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// Each path holds one of the two mutexes and the writer holds both.
class DifferentLocks {
 public:
  bool poll(bool choose) {
    std::unique_lock<std::mutex> a(mutex_, std::defer_lock);
    std::unique_lock<std::mutex> b(other_, std::defer_lock);
    if (choose) {
      a.lock();
    } else {
      b.lock();
    }
    return ready_ok();
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// The same mutex locked through itself or a reference to it.
class RawDifferentSpellings {
 public:
  bool poll(bool choose) {
    {
      std::lock_guard<std::mutex> lock(other_);
    }
    auto& alias = mutex_;
    if (choose) {
      mutex_.lock();
    } else {
      alias.lock();
    }
    bool ready = ready_ok();
    mutex_.unlock();
    return ready;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// FN: unlocked through a reference to the mutex, a different name for it.
class RawAliasUnlock {
 public:
  bool poll(bool choose) {
    {
      std::unique_lock<std::mutex> lock(other_);
      wait_like(lock);
    }
    auto& alias = mutex_;
    mutex_.lock();
    alias.unlock();
    return FN_ready_bad() || choose;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool FN_ready_bad() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// Unlocked through a pointer that only ever points at the guard.
class ReassignedPointer {
 public:
  bool poll(bool choose) {
    std::unique_lock<std::mutex> lock(mutex_);
    wait_like(lock);
    std::unique_lock<std::mutex>* pointer = &lock;
    if (choose) {
      pointer = &lock;
    }
    pointer->unlock();
    return ready_bad();
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_bad() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// FN: unlocked through the reference a helper returns.
class UnlockedThroughHelperResult {
 public:
  bool poll(bool choose) {
    std::unique_lock<std::mutex> lock(mutex_);
    wait_like(lock);
    identity(lock).unlock();
    return FN_ready_bad() || choose;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool FN_ready_bad() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// FN: a callee locks, an adopting guard unlocks at the end of its scope.
class RawCalleeAdopt {
 public:
  bool poll(bool choose) {
    {
      lock_or_die(mutex_);
      std::unique_lock<std::mutex> lock(mutex_, std::adopt_lock);
      wait_like(lock);
    }
    return FN_ready_bad() || choose;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool FN_ready_bad() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// FN: a callee whose own guard inflates its lock count leaves nothing held.
class FakeAcquirer {
 public:
  bool poll(bool choose) {
    {
      std::lock_guard<std::mutex> lock(other_);
    }
    lock_and_wait(mutex_);
    return FN_ready_bad() || choose;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool FN_ready_bad() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// The unprotected call reads a fresh local and only passes this object along.
class UnusedActual {
 public:
  bool poll() {
    UnusedActual local;
    bool ready;
    {
      std::lock_guard<std::mutex> lock(mutex_);
      ready = ready_ok(local);
    }
    return local.ready_ok(*this) || ready;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok(const UnusedActual&) { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
};

// release() leaves the mutex locked after the guard that held it is gone.
class DetachedLock {
 public:
  bool poll() {
    std::mutex* mutex;
    {
      std::unique_lock<std::mutex> lock(mutex_);
      wait_like(lock);
      mutex = lock.release();
    }
    bool ready = ready_ok();
    mutex->unlock();
    return ready;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// The lock is swapped into a guard that outlives the local one.
class SwappedToMember {
 public:
  bool poll() {
    GuardSlot slot;
    {
      std::unique_lock<std::mutex> lock(mutex_);
      wait_like(lock);
      lock.swap(slot.guard);
    }
    return ready_ok();
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// The lock is moved into a guard that outlives the local one.
class MovedToMember {
 public:
  bool poll() {
    GuardSlot slot;
    {
      std::unique_lock<std::mutex> lock(mutex_);
      wait_like(lock);
      slot.guard = std::move(lock);
    }
    return ready_ok();
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// A callee given a local guard locks a guard in another object, which outlives the local one.
class LockedThroughSlot {
 public:
  bool poll() {
    GuardSlot slot{std::unique_lock<std::mutex>(mutex_, std::defer_lock)};
    {
      std::unique_lock<std::mutex> lock(other_);
      wait_like(lock);
      lock_slot(lock, slot);
    }
    return ready_ok();
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// A callee given a local guard locks another guard, a member here.
class HelperOtherActual {
 public:
  HelperOtherActual() : external_(mutex_, std::defer_lock) {}

  bool poll() {
    {
      std::unique_lock<std::mutex> lock(other_);
      wait_like(lock);
      lock_second(lock, external_);
    }
    bool ready = ready_ok();
    external_.unlock();
    return ready;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  std::unique_lock<std::mutex> external_;
  bool ready_ = false;
};

// A callee points the pointer at another guard before it is unlocked through it.
class IndirectGuardAlias {
 public:
  bool poll() {
    std::unique_lock<std::mutex> held(mutex_);
    wait_like(held);
    {
      std::unique_lock<std::mutex> auxiliary(other_);
      std::unique_lock<std::mutex>* pointer = &held;
      retarget(pointer, auxiliary);
      pointer->unlock();
    }
    return ready_ok();
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// Two mutexes of one array collapse under one name; unlocking one leaves the other held.
class RawIndexed {
 public:
  bool poll() {
    {
      std::lock_guard<std::mutex> marker(marker_);
    }
    mutexes_[0].lock();
    mutexes_[1].lock();
    mutexes_[1].unlock();
    bool ready = ready_ok();
    mutexes_[0].unlock();
    return ready;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutexes_[0]);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex marker_;
  std::mutex mutexes_[2];
  bool ready_ = false;
};

// A pointer rebound between two locks; unlocking through it leaves the first mutex held.
class RawRebound {
 public:
  bool poll() {
    {
      std::lock_guard<std::mutex> marker(marker_);
    }
    std::mutex* mutex = &first_;
    mutex->lock();
    mutex = &second_;
    mutex->lock();
    mutex->unlock();
    bool ready = ready_ok();
    first_.unlock();
    return ready;
  }

  void set() {
    std::lock_guard<std::mutex> lock(first_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex marker_;
  std::mutex first_;
  std::mutex second_;
  bool ready_ = false;
};

// The same thread loop with an ownership check as well as the wait in the scope, as libc++'s
// timed waits have: the check alone makes the count outlive the scope.
class AfterCheckedConditionWait {
 public:
  void start() {
    thread_ = std::thread([this]() {
      while (true) {
        {
          std::unique_lock<std::mutex> lock(mutex_);
          wait_like(lock);
          cv_.wait_for(lock, std::chrono::milliseconds(10));
        }
        if (ready_bad()) {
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
  bool ready_bad() { return ready_; }

 private:
  std::mutex mutex_;
  std::condition_variable cv_;
  bool ready_ = false;
  std::thread thread_;
};

// Two guards on two elements of one array: when the inner one goes, the outer one still holds.
class IndexedGuards {
 public:
  bool poll() {
    std::lock_guard<std::mutex> lock(gates_[0]);
    {
      std::lock_guard<std::mutex> auxiliary(gates_[1]);
    }
    return ready_ok();
  }

  void set() {
    std::lock_guard<std::mutex> lock(gates_[0]);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex gates_[2];
  bool ready_ = false;
};

// The same with two named mutexes.
class DistinctGuards {
 public:
  bool poll() {
    std::lock_guard<std::mutex> lock(mutex_);
    {
      std::lock_guard<std::mutex> auxiliary(other_);
    }
    return ready_ok();
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// Two guards on mutexes reached through one pointer, rebound between them.
class ReboundGuards {
 public:
  bool poll() {
    std::mutex* current = &mutex_;
    std::unique_lock<std::mutex> lock(*current);
    current = &other_;
    {
      std::unique_lock<std::mutex> auxiliary(*current);
    }
    return ready_ok();
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// A shared lock on one element outlives a scoped lock on another element and a second mutex.
class ScopedAndShared {
 public:
  bool poll() {
    std::shared_lock<std::shared_mutex> lock(gates_[0]);
    {
      std::scoped_lock auxiliary(gates_[1], other_);
    }
    return ready_ok();
  }

  void set() {
    std::unique_lock<std::shared_mutex> lock(gates_[0]);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::shared_mutex gates_[2];
  std::mutex other_;
  bool ready_ = false;
};

// Exactly one of two tests of the same flag locks the guard.
class CorrelatedBranches {
 public:
  bool poll(bool first) {
    std::unique_lock<std::mutex> lock(mutex_, std::defer_lock);
    if (first) {
      lock.lock();
    }
    if (!first) {
      lock.lock();
    }
    return ready_ok();
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
};

thread_local std::mutex* selected_mutex;

// A thread-local pointer rebound between two raw locks; unlocking through it leaves the first held.
class GlobalReboundRaw {
 public:
  bool poll() {
    {
      std::lock_guard<std::mutex> marker(marker_);
    }
    selected_mutex = &mutex_;
    selected_mutex->lock();
    selected_mutex = &other_;
    selected_mutex->lock();
    selected_mutex->unlock();
    bool ready = ready_ok();
    mutex_.unlock();
    return ready;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex marker_;
  std::mutex mutex_;
  std::mutex other_;
  bool ready_ = false;
};

// One path holds the left mutex and an auxiliary one, the other the right mutex; the writer takes
// both, and the auxiliary ending leaves either path protected.
class JoinThenRelease {
 public:
  bool poll(bool choose) {
    std::unique_lock<std::mutex> left(left_, std::defer_lock);
    std::unique_lock<std::mutex> right(right_, std::defer_lock);
    {
      std::unique_lock<std::mutex> auxiliary(unrelated_, std::defer_lock);
      if (choose) {
        left.lock();
        auxiliary.lock();
      } else {
        right.lock();
      }
    }
    return ready_ok();
  }

  void set() {
    std::lock_guard<std::mutex> left(left_);
    std::lock_guard<std::mutex> right(right_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex left_;
  std::mutex right_;
  std::mutex unrelated_;
  bool ready_ = false;
};

// Two guards on one recursive mutex: when the inner one goes, the outer one still holds it.
class RecursiveGuards {
 public:
  bool poll() {
    std::lock_guard<std::recursive_mutex> lock(mutex_);
    {
      std::lock_guard<std::recursive_mutex> inner(mutex_);
    }
    return ready_ok();
  }

  void set() {
    std::lock_guard<std::recursive_mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::recursive_mutex mutex_;
  bool ready_ = false;
};

// A thread loop that waits with a predicate capturing this, checking ownership first, and calls
// the helper after the guard's scope.
class AfterPredicateWait {
 public:
  void start() {
    thread_ = std::thread([this]() {
      while (true) {
        {
          std::unique_lock<std::mutex> lock(mutex_);
          wait_like(lock);
          cv_.wait_for(lock, std::chrono::milliseconds(10), [this] { return stopped_; });
        }
        if (ready_bad()) {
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
  bool ready_bad() { return ready_; }

 private:
  std::mutex mutex_;
  std::condition_variable cv_;
  bool ready_ = false;
  bool stopped_ = false;
  std::thread thread_;
};

struct LockBase {
  std::mutex mutex;
};

struct LeftLock : LockBase {};
struct RightLock : LockBase {};

// Two base classes' mutexes, which the capture names alike: unlocking the right one leaves the left
// one, which the writer takes, held.
class AdjustedBaseLocks : LeftLock, RightLock {
 public:
  bool poll() {
    { std::lock_guard<std::mutex> marker(marker_); }
    static_cast<LeftLock&>(*this).mutex.lock();
    static_cast<RightLock&>(*this).mutex.lock();
    static_cast<RightLock&>(*this).mutex.unlock();
    bool ready = ready_ok();
    static_cast<LeftLock&>(*this).mutex.unlock();
    return ready;
  }

  void set() {
    std::lock_guard<std::mutex> lock(static_cast<LeftLock&>(*this).mutex);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex marker_;
  bool ready_ = false;
};

// defined elsewhere, and each of them locks the mutex it is given, or reaches through its argument
void lock_elsewhere(std::mutex& mutex);
void lock_through_const_ref(const std::unique_lock<std::mutex>& lock);
extern void (*lock_through_pointer)(std::mutex& mutex);

struct LockService {
  virtual void lock(std::mutex& mutex) const = 0;
};

const LockService& lock_service();

class OwnerAcquire;
void lock_owner_elsewhere(OwnerAcquire* owner);

// defined elsewhere: takes nothing a lock can be reached from
void log_elsewhere(int value);

// After the guard's scope a callee defined elsewhere takes the mutex it is given, and the helper
// is called with it held.
class ExternalAcquire {
 public:
  bool poll() {
    {
      std::unique_lock<std::mutex> lock(mutex_);
      wait_like(lock);
    }
    lock_elsewhere(mutex_);
    bool ready = ready_ok();
    mutex_.unlock();
    return ready;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
};

// After the guard's scope a callee defined elsewhere locks a deferred guard it is given by const
// reference, and the helper is called with it held.
class ConstRefAcquire {
 public:
  bool poll() {
    {
      std::unique_lock<std::mutex> lock(mutex_);
      wait_like(lock);
    }
    std::unique_lock<std::mutex> deferred(mutex_, std::defer_lock);
    lock_through_const_ref(deferred);
    return ready_ok();
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
};

// After the guard's scope a call through a function pointer takes the mutex it is given, and the
// helper is called with it held.
class PointerAcquire {
 public:
  bool poll() {
    {
      std::unique_lock<std::mutex> lock(mutex_);
      wait_like(lock);
    }
    lock_through_pointer(mutex_);
    bool ready = ready_ok();
    mutex_.unlock();
    return ready;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
};

// After the guard's scope a virtual call takes the mutex it is given, and the helper is called
// with it held.
class VirtualAcquire {
 public:
  bool poll() {
    {
      std::unique_lock<std::mutex> lock(mutex_);
      wait_like(lock);
    }
    lock_service().lock(mutex_);
    bool ready = ready_ok();
    mutex_.unlock();
    return ready;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
};

// After the guard's scope a callee defined elsewhere is given the object that owns the mutex and
// locks it, and the helper is called with it held.
class OwnerAcquire {
 public:
  bool poll() {
    {
      std::unique_lock<std::mutex> lock(mutex_);
      wait_like(lock);
    }
    lock_owner_elsewhere(this);
    bool ready = ready_ok();
    mutex_.unlock();
    return ready;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
};

struct OwnerLocker {
  virtual void lock_owner() const = 0;
};

// defined elsewhere: an implementation that locks the mutex of the object it was made for
const OwnerLocker& owner_locker();

// After the guard's scope a virtual call on an interface, given nothing else, takes the mutex
// through state its type does not show, and the helper is called with it held.
class InterfaceAcquire {
 public:
  bool poll() {
    {
      std::unique_lock<std::mutex> lock(mutex_);
      wait_like(lock);
    }
    owner_locker().lock_owner();
    bool ready = ready_ok();
    mutex_.unlock();
    return ready;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
};

// After the guard's scope a stored callback, set elsewhere to lock the mutex, is called, and the
// helper is called with it held.
class CallbackAcquire {
 public:
  bool poll() {
    {
      std::unique_lock<std::mutex> lock(mutex_);
      wait_like(lock);
    }
    acquire_();
    bool ready = ready_ok();
    mutex_.unlock();
    return ready;
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

  std::function<void()> acquire_;

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
};

std::mutex global_mutex;

void lock_global_elsewhere();

// A callee defined elsewhere takes a global mutex the caller unlocks afterwards.
class ExternalGlobalAcquire {
 public:
  bool poll() {
    {
      std::unique_lock<std::mutex> lock(global_mutex);
      wait_like(lock);
    }
    lock_global_elsewhere();
    bool ready = ready_ok();
    global_mutex.unlock();
    return ready;
  }

  void set() {
    std::lock_guard<std::mutex> lock(global_mutex);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  bool ready_ = false;
};

// A callee defined elsewhere that cannot reach a lock does not hide the read after the scope.
class ExternalUnrelatedCall {
 public:
  void start() {
    thread_ = std::thread([this]() {
      while (true) {
        {
          std::unique_lock<std::mutex> lock(mutex_);
          wait_like(lock);
        }
        log_elsewhere(1);
        if (ready_bad()) {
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
  bool ready_bad() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
  std::thread thread_;
};

class SharedLock {
 public:
  bool poll() {
    std::shared_lock<std::shared_mutex> lock(mutex_);
    return ready_ok();
  }

  void set() {
    std::lock_guard<std::shared_mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool ready_ok() { return ready_; }

 private:
  std::shared_mutex mutex_;
  bool ready_ = false;
};

} // namespace guard_scope_credit
