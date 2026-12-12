/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>
#include <utility>

// Whether a std::unique_lock holds its mutex can be tested with operator bool or owns_lock(). When
// the test says it does not, the guard's own lock() takes back the acquisition the guard made, not
// a second one, as long as no other acquisition of that mutex is counted.
namespace guard_ownership_test {

void callback(int);
bool cond();

using Lock = std::unique_lock<std::mutex>;

class OperatorBool {
 public:
  void lock_if_not_held_ok() {
    Lock guard{mutex_};
    if (!guard) {
      guard.lock();
    }
  }

 private:
  std::mutex mutex_;
};

class OwnsLock {
 public:
  void lock_if_not_held_ok() {
    Lock guard{mutex_};
    if (!guard.owns_lock()) {
      guard.lock();
    }
  }

 private:
  std::mutex mutex_;
};

// a receive loop: the callee unlocks the caller's guard before a user callback on some paths, and
// the loop takes the mutex again only when the guard does not hold it
class ReceiveLoop {
 public:
  int receive_ok(int n) {
    Lock guard{mutex_};
    int result = 0;
    for (int i = 0; i < n; ++i) {
      if (!guard) {
        guard.lock();
      }
      result += dispatch(i, guard);
    }
    return result;
  }

 private:
  int dispatch(int i, Lock& guard) {
    if (i % 2 == 0) {
      return state_;
    }
    // don't hold the lock during the callback
    guard.unlock();
    callback(i);
    return 0;
  }

  std::mutex mutex_;
  int state_ = 0;
};

// the same with owns_lock(), the callee unlocking on one path only
class MaybeReleased {
 public:
  void relock_if_released_ok() {
    Lock guard{mutex_};
    maybe_release(guard);
    if (!guard.owns_lock()) {
      guard.lock();
    }
  }

 private:
  void maybe_release(Lock& guard) {
    if (cond()) {
      guard.unlock();
      callback(0);
    }
  }
  std::mutex mutex_;
};

// a guard handed to a callee by value: the callee drops the mutex around the callback with a
// reverse guard, takes it back, and releases it when the guard dies
template <class L>
class UnlockGuard {
 public:
  explicit UnlockGuard(L& l) : l_(l) { l_.unlock(); }
  ~UnlockGuard() { l_.lock(); }

 private:
  L& l_;
};

class HandedOff {
 public:
  void handoff_then_take_ok() {
    Lock l(mutex_);
    consume(std::move(l));
    std::lock_guard<std::mutex> g(mutex_);
  }

 private:
  void consume(Lock l) {
    UnlockGuard<Lock> unlocked(l);
    callback(0);
  }
  std::mutex mutex_;
};

// Genuine re-locks. One class per row, because a deadlock is reported once per lock.

// takes the mutex on the branch where the guard holds it
class LockIfHeld {
 public:
  void lock_if_held_bad() {
    Lock guard{mutex_};
    if (guard) {
      std::lock_guard<std::mutex> g(mutex_);
    }
  }

 private:
  std::mutex mutex_;
};

class LockIfOwned {
 public:
  void lock_if_owned_bad() {
    Lock guard{mutex_};
    if (guard.owns_lock()) {
      std::lock_guard<std::mutex> g(mutex_);
    }
  }

 private:
  std::mutex mutex_;
};

// a callee that keeps the caller's guard and takes the mutex again
class RelockInCallee {
 public:
  void relock_bad() {
    Lock guard{mutex_};
    take_again(guard);
  }

 private:
  void take_again(Lock& /* guard */) {
    std::lock_guard<std::mutex> g(mutex_);
    callback(0);
  }
  std::mutex mutex_;
};

// the test is about another guard: this one still holds its mutex
class OtherGuardTested {
 public:
  void test_other_guard_bad() {
    Lock guard{mutex_};
    Lock other{other_mutex_, std::defer_lock};
    if (!other) {
      std::lock_guard<std::mutex> g(mutex_);
    }
  }

 private:
  std::mutex mutex_;
  std::mutex other_mutex_;
};

// the result of a test kept and used after the guard took the mutex: it no longer tells the state
class StaleOwnsLock {
 public:
  void stale_test_bad() {
    Lock guard{mutex_, std::defer_lock};
    bool held = guard.owns_lock();
    guard.lock();
    if (!held) {
      std::lock_guard<std::mutex> g(mutex_);
    }
  }

 private:
  std::mutex mutex_;
};

class StaleOperatorBool {
 public:
  void stale_test_bad() {
    Lock guard{mutex_, std::defer_lock};
    bool held = static_cast<bool>(guard);
    guard.lock();
    if (!held) {
      std::lock_guard<std::mutex> g(mutex_);
    }
  }

 private:
  std::mutex mutex_;
};

// Known false positive: only a test result used at once counts; one kept in a variable, which the
// program may write again, is not used.
class StoredTest {
 public:
  void FP_stored_test_ok() {
    Lock guard{mutex_};
    bool held = guard.owns_lock();
    if (!held) {
      guard.lock();
    }
  }

 private:
  std::mutex mutex_;
};

class ElseBranch {
 public:
  void lock_in_else_ok() {
    Lock guard{mutex_};
    if (guard.owns_lock()) {
      callback(0);
    } else {
      guard.lock();
    }
  }

 private:
  std::mutex mutex_;
};

// Known false positive: the test is in a callee that gets the guard by reference. The callee's
// summary can only say that it takes the caller's mutex, not that it does so only when the guard
// does not hold it.
class TestInCallee {
 public:
  void FP_test_in_callee_ok() {
    Lock guard{mutex_};
    relock_if_needed(guard);
  }

 private:
  void relock_if_needed(Lock& guard) {
    if (!guard) {
      guard.lock();
    }
  }
  std::mutex mutex_;
};

// Known false positive: only the guard's own lock() takes its acquisition back. Another guard
// taking the mutex on the branch where the guard was released is still counted as a second one.
class LockGuardAfterRelease {
 public:
  void FP_lock_guard_if_released_ok() {
    Lock guard{mutex_};
    maybe_release(guard);
    if (!guard) {
      std::lock_guard<std::mutex> g(mutex_);
    }
  }

 private:
  void maybe_release(Lock& guard) {
    if (cond()) {
      guard.unlock();
    }
  }
  std::mutex mutex_;
};

// the tested guard never took the mutex: another guard holds it, and the tested guard's lock()
// would wait for it
class SecondGuardSameMutex {
 public:
  void relock_bad() {
    Lock owner{mutex_};
    Lock deferred{mutex_, std::defer_lock};
    if (!deferred.owns_lock()) {
      deferred.lock();
    }
  }

 private:
  std::mutex mutex_;
};

// the gate is held by another guard on both paths, so the two orders cannot interleave
class CommonGate {
 public:
  void forward_ok() {
    std::lock_guard<std::mutex> gate{gate_};
    Lock deferred{gate_, std::defer_lock};
    if (!deferred.owns_lock()) {
      std::lock_guard<std::mutex> a{first_};
      std::lock_guard<std::mutex> b{second_};
    }
  }

  void reverse_ok() {
    std::lock_guard<std::mutex> gate{gate_};
    std::lock_guard<std::mutex> b{second_};
    std::lock_guard<std::mutex> a{first_};
  }

 private:
  std::mutex gate_;
  std::mutex first_;
  std::mutex second_;
};

// the test right after the guard took the gate cannot fail: the branch changes nothing
class GateOnEveryPath {
 public:
  void forward_ok() {
    Lock gate{gate_};
    if (!gate.owns_lock()) {
      std::lock_guard<std::mutex> a{first_};
      std::lock_guard<std::mutex> b{second_};
    }
  }

  void reverse_ok() {
    std::lock_guard<std::mutex> gate{gate_};
    std::lock_guard<std::mutex> b{second_};
    std::lock_guard<std::mutex> a{first_};
  }

 private:
  std::mutex gate_;
  std::mutex first_;
  std::mutex second_;
};

// a test result written again before the branch
class OverwrittenResult {
 public:
  void relock_bad() {
    Lock owner{mutex_};
    bool held = owner.owns_lock();
    held = false;
    if (!held) {
      std::lock_guard<std::mutex> again{mutex_};
    }
  }

 private:
  std::mutex mutex_;
};

class OverwrittenThroughPointer {
 public:
  void relock_bad() {
    Lock owner{mutex_};
    bool held = owner.owns_lock();
    bool* result = &held;
    *result = false;
    if (!held) {
      std::lock_guard<std::mutex> again{mutex_};
    }
  }

 private:
  std::mutex mutex_;
};

// release() leaves the mutex locked
class DetachedGuard {
 public:
  void relock_bad() {
    Lock owner{mutex_};
    std::mutex* mutex = owner.release();
    if (!owner) {
      std::lock_guard<std::mutex> again{mutex_};
    }
    mutex->unlock();
  }

 private:
  std::mutex mutex_;
};

// after the swap another guard holds the mutex
class SwappedGuard {
 public:
  void relock_bad() {
    Lock owner{mutex_};
    Lock deferred{other_, std::defer_lock};
    owner.swap(deferred);
    if (!owner.owns_lock()) {
      std::lock_guard<std::mutex> again{mutex_};
    }
  }

 private:
  std::mutex mutex_;
  std::mutex other_;
};

class MoveAssignedGuard {
 public:
  void relock_bad() {
    Lock owner{mutex_};
    Lock deferred{mutex_, std::defer_lock};
    deferred = std::move(owner);
    if (!owner.owns_lock()) {
      std::lock_guard<std::mutex> again{mutex_};
    }
  }

 private:
  std::mutex mutex_;
};

// a scoped guard of its own whose operator bool reports something else than ownership
class __attribute__((scoped_lockable)) StatusGuard {
 public:
  explicit StatusGuard(std::mutex& m) __attribute__((exclusive_lock_function(m))) : mutex_(m) {
    m.lock();
  }
  ~StatusGuard() __attribute__((unlock_function())) { mutex_.unlock(); }
  explicit operator bool() const { return false; }

 private:
  std::mutex& mutex_;
};

class CustomStatusGuard {
 public:
  void relock_bad() {
    StatusGuard guard{mutex_};
    if (!guard) {
      std::lock_guard<std::mutex> again{mutex_};
    }
  }

 private:
  std::mutex mutex_;
};

// a helper swaps the guards: the other guard now owns the mutex
class SwapInHelper {
 public:
  void relock_bad() {
    Lock from{mutex_};
    Lock to{mutex_, std::defer_lock};
    transfer(from, to);
    if (!from.owns_lock()) {
      from.lock();
    }
  }

 private:
  static void transfer(Lock& from, Lock& to) { from.swap(to); }
  std::mutex mutex_;
};

// the same through pointers kept in an object
class SwapThroughFields {
 public:
  void relock_bad() {
    Lock from{mutex_};
    Lock to{mutex_, std::defer_lock};
    Transfer pair{&from, &to};
    pair.apply();
    if (!from.owns_lock()) {
      from.lock();
    }
  }

 private:
  struct Transfer {
    Lock* from;
    Lock* to;
    void apply() { from->swap(*to); }
  };
  std::mutex mutex_;
};

// a callee detaches the guard, and the mutex stays locked
class DetachInCallee {
 public:
  void relock_bad() {
    Lock guard{mutex_};
    detach(guard);
    if (!guard) {
      guard.lock();
    }
  }

 private:
  void detach(Lock& guard) { guard.release(); }
  std::mutex mutex_;
};

// a callee moves the guard into a member, which keeps the mutex
class MoveOutInCallee {
 public:
  void relock_bad() {
    Lock guard{mutex_};
    stash(guard);
    if (!guard) {
      guard.lock();
    }
  }

 private:
  void stash(Lock& guard) { held_ = std::move(guard); }
  std::mutex mutex_;
  Lock held_;
};

// the not-owned branch right after the guard took the gate cannot run: relocking and unlocking
// there must not make first and second look taken without the gate
class ImpossibleBranchGate {
 public:
  void forward_ok() {
    Lock gate{gate_};
    if (!gate.owns_lock()) {
      gate.lock();
      gate.unlock();
      std::lock_guard<std::mutex> a{first_};
      std::lock_guard<std::mutex> b{second_};
    }
  }

  void reverse_ok() {
    Lock gate{gate_};
    std::lock_guard<std::mutex> b{second_};
    std::lock_guard<std::mutex> a{first_};
  }

 private:
  std::mutex gate_;
  std::mutex first_;
  std::mutex second_;
};

} // namespace guard_ownership_test
