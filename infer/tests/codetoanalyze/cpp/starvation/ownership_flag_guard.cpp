/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>

// A hand-written guard whose unlock() and lock() act only under its ownership flag. Its
// destructor releases under the flag as well, which is what makes it a guard. Whether a LOCAL
// guard owns its lock is followed only while every use of it is understood; a guard passed to
// another procedure, or changed in any other way, is assumed to hold its lock, as before. Each
// case is its own class: deadlocks are reported once per file and per class-qualified lock field.
namespace ownership_flag_guard {

void work();

class Guard {
 public:
  explicit Guard(std::mutex& m) : m_(m), owns_(true) { m_.lock(); }

  ~Guard() {
    if (owns_) {
      m_.unlock();
    }
  }

  void unlock() {
    if (owns_) {
      owns_ = false;
      m_.unlock();
    }
  }

  void lock() {
    if (!owns_) {
      m_.lock();
      owns_ = true;
    }
  }

  // releases on a condition other than ownership: the lock may still be held afterwards
  void unlock_if(bool b) {
    if (b) {
      unlock();
    }
  }

  // gives the ownership up, leaving the mutex locked
  std::mutex* release() {
    owns_ = false;
    return &m_;
  }

 private:
  std::mutex& m_;
  bool owns_;
};

class UnlockThenLock {
 public:
  void unlock_then_lock_ok() {
    Guard g(m_);
    work();
    g.unlock();
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  std::mutex m_;
};

class UnlockThenLockInLambda {
 public:
  void lambda_ok() {
    auto f = [this] {
      Guard g(m_);
      g.unlock();
      std::lock_guard<std::mutex> l(m_);
    };
    f();
  }

 private:
  std::mutex m_;
};

// NOT FIXED. A guard passed by reference to a helper is assumed to hold its lock from then on:
// what the helper does to its flag, possibly through another reference to the same guard, is not
// followed. The helper's unlock() is therefore not seen, and the acquisition after it still reads
// as a self deadlock. The same holds for the four FP_ cases below that pass the guard on.
class HelperUnlocks {
 public:
  void FP_helper_unlocks_then_lock_ok() {
    Guard g(m_);
    release(g);
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  void release(Guard& g) { g.unlock(); }

  std::mutex m_;
};

class HelperUnlocksAndLocks {
 public:
  void FP_helper_relocks_by_name_ok() {
    Guard g(m_);
    relock(g);
  }

 private:
  void relock(Guard& g) {
    g.unlock();
    std::lock_guard<std::mutex> l(m_);
  }

  std::mutex m_;
};

// a lambda passes its guard to a helper that gives it up and then calls a method taking the
// mutex by name
class SendFromLambda {
 public:
  int FP_lambda_send_ok() {
    return [this] {
      Guard lock(m_);
      return send(lock);
    }();
  }

 private:
  int send_buffer() {
    std::lock_guard<std::mutex> l(m_);
    return 0;
  }

  int send(Guard& lock) {
    lock.unlock();
    return send_buffer();
  }

  std::mutex m_;
};

// the same shape with a built-in guard
class SendFromLambdaUniqueLock {
 public:
  int lambda_send_ok() {
    return [this] {
      std::unique_lock<std::mutex> lock(m_);
      return send(lock);
    }();
  }

 private:
  int send_buffer() {
    std::lock_guard<std::mutex> l(m_);
    return 0;
  }

  int send(std::unique_lock<std::mutex>& lock) {
    lock.unlock();
    return send_buffer();
  }

  std::mutex m_;
};

class UnlockLockThenLock {
 public:
  void unlock_lock_then_lock_bad() {
    Guard g(m_);
    g.unlock();
    work();
    g.lock();
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  std::mutex m_;
};

class HelperRetakes {
 public:
  void helper_retakes_then_lock_bad() {
    Guard g(m_);
    retake(g);
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  void retake(Guard& g) {
    g.unlock();
    work();
    g.lock();
  }

  std::mutex m_;
};

class HelperLocksReleasedGuard {
 public:
  void helper_locks_then_lock_bad() {
    Guard g(m_);
    g.unlock();
    take(g);
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  void take(Guard& g) { g.lock(); }

  std::mutex m_;
};

class ConditionalUnlock {
 public:
  void unlock_if_then_lock_bad(bool b) {
    Guard g(m_);
    g.unlock_if(b);
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  std::mutex m_;
};

class Relock {
 public:
  void relock_bad() {
    Guard g(m_);
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  std::mutex m_;
};

class RelockInLambda {
 public:
  void lambda_bad() {
    auto f = [this] {
      Guard g(m_);
      std::lock_guard<std::mutex> l(m_);
    };
    f();
  }

 private:
  std::mutex m_;
};

// lock() on a guard that still owns its lock takes nothing, so the callee leaves nothing held. The
// call is on one branch so that the caller can exit balanced and a leaked lock would be reported.
class LockWhileOwning {
 public:
  void branch_then_lock_ok(bool b) {
    if (b) {
      lock_while_owning();
      std::lock_guard<std::mutex> l(m_);
    }
  }

 private:
  void lock_while_owning() {
    Guard g(m_);
    work();
    g.lock();
  }

  std::mutex m_;
};

// a mutex class, not a guard: no constructor takes a lock, though the destructor releases one
class OwnMutex {
 public:
  void lock() {
    m_.lock();
    locked_ = true;
  }

  void unlock() {
    locked_ = false;
    m_.unlock();
  }

  ~OwnMutex() {
    if (locked_) {
      m_.unlock();
    }
  }

 private:
  std::mutex m_;
  bool locked_ = false;
};

// locking it through a reference still names the mutex inside it, as locking it directly does
class LockMutexInHelper {
 public:
  void lock_then_take_bad(bool b) {
    if (b) {
      a_.lock();
      take(a_);
    }
  }

 private:
  void take(OwnMutex& m) { m.lock(); }

  OwnMutex a_;
};

// the guard does not own the mutex held by another acquisition, so lock() still takes it
class ExternalHoldThenLock {
 public:
  void external_hold_then_lock_bad() {
    Guard g(m_);
    g.unlock();
    std::lock_guard<std::mutex> l(m_);
    g.lock();
  }

 private:
  std::mutex m_;
};

// the destructor of a guard that gave its lock up leaves another acquisition held
class LockAfterRelease {
 public:
  void lock_after_release_bad(bool b) {
    if (b) {
      {
        Guard g(m_);
        g.unlock();
        m_.lock();
      }
      std::lock_guard<std::mutex> l(m_);
    }
  }

 private:
  std::mutex m_;
};

// lock() through a reference on a guard that owns its lock takes nothing: the guard is taken to
// hold its lock, which it does
class RedundantHelperLock {
 public:
  void redundant_helper_lock_ok(bool b) {
    Guard g(m_);
    if (b) {
      take(g);
    }
  }

 private:
  void take(Guard& g) { g.lock(); }

  std::mutex m_;
};

// NOT FIXED, as for HelperUnlocks: once passed on, the guard is taken to hold its lock even after
// its own unlock()
class RedundantHelperLockThenTake {
 public:
  void FP_redundant_helper_lock_then_take_ok(bool b) {
    Guard g(m_);
    if (b) {
      take(g);
    }
    g.unlock();
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  void take(Guard& g) { g.lock(); }

  std::mutex m_;
};

// NOT FIXED, as for HelperUnlocks: the callee's last transition releases the lock
class HelperLocksThenUnlocks {
 public:
  void FP_helper_locks_then_unlocks_ok() {
    Guard g(m_);
    cycle(g);
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  void cycle(Guard& g) {
    g.lock();
    g.unlock();
  }

  std::mutex m_;
};

class HelperRetakesReleasedGuard {
 public:
  void helper_retakes_then_lock_bad() {
    Guard g(m_);
    g.unlock();
    cycle(g);
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  void cycle(Guard& g) {
    g.unlock();
    g.lock();
  }

  std::mutex m_;
};

// unlock() after the ownership was given up otherwise releases nothing
class ReleaseThenUnlock {
 public:
  void release_then_unlock_then_lock_bad() {
    Guard g(m_);
    g.release();
    g.unlock();
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  std::mutex m_;
};

// a guard that releases, or takes, its lock on some paths only may hold it afterwards
class UnlockOnSomePaths {
 public:
  void unlock_on_some_paths_then_lock_bad(bool b) {
    Guard g(m_);
    if (b) {
      g.unlock();
    }
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  std::mutex m_;
};

class LockOnSomePaths {
 public:
  void lock_on_some_paths_then_lock_bad(bool b) {
    Guard g(m_);
    g.unlock();
    if (b) {
      g.lock();
    }
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  std::mutex m_;
};

// a callee that releases, or takes, the lock on some paths only may leave it held
class HelperMayUnlock {
 public:
  void helper_may_unlock_then_lock_bad(bool b) {
    Guard g(m_);
    release_if(g, b);
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  void release_if(Guard& g, bool b) {
    if (b) {
      g.unlock();
    }
  }

  std::mutex m_;
};

class HelperMayLock {
 public:
  void helper_may_lock_then_lock_bad(bool b) {
    Guard g(m_);
    g.unlock();
    take_if(g, b);
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  void take_if(Guard& g, bool b) {
    if (b) {
      g.lock();
    }
  }

  std::mutex m_;
};

// unlock() tests a condition besides the ownership flag: the lock may still be held afterwards
class ConditionalGuard {
 public:
  ConditionalGuard(std::mutex& m, bool allow_unlock)
      : m_(m), owns_(true), allow_unlock_(allow_unlock) {
    m_.lock();
  }

  ~ConditionalGuard() {
    if (owns_) {
      m_.unlock();
    }
  }

  void unlock() {
    if (owns_ && allow_unlock_) {
      m_.unlock();
      owns_ = false;
    }
  }

 private:
  std::mutex& m_;
  bool owns_;
  bool allow_unlock_;
};

class PartialRelease {
 public:
  void partial_release_then_take_bad(bool b) {
    ConditionalGuard g(m_, b);
    g.unlock();
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  std::mutex m_;
};

class PartialReleaseInHelper {
 public:
  void partial_release_then_take_bad(bool b) {
    ConditionalGuard g(m_, b);
    release(g);
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  void release(ConditionalGuard& g) { g.unlock(); }

  std::mutex m_;
};

// lock() tests a condition besides the ownership flag: it may take nothing
class GatedRetake {
 public:
  GatedRetake(std::mutex& m, bool allow_lock)
      : m_(m), owns_(true), allow_lock_(allow_lock) {
    m_.lock();
  }

  ~GatedRetake() {
    if (owns_) {
      m_.unlock();
    }
  }

  void unlock() {
    m_.unlock();
    owns_ = false;
  }

  void lock() {
    if (!owns_ && allow_lock_) {
      m_.lock();
      owns_ = true;
    }
  }

 private:
  std::mutex& m_;
  bool owns_;
  bool allow_lock_;
};

class DeniedRetake {
 public:
  void denied_retake_then_take_ok() {
    GatedRetake g(m_, false);
    g.unlock();
    g.lock();
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  std::mutex m_;
};

// such a lock() takes nothing, as before, even when it does take the lock
class GatedRetakeWhileHeld {
 public:
  void FN_external_hold_then_gated_lock_bad() {
    GatedRetake g(m_, true);
    g.unlock();
    std::lock_guard<std::mutex> l(m_);
    g.lock();
  }

 private:
  std::mutex m_;
};

// unlock() releases a lock the destructor does not
class TwoRoles {
 public:
  TwoRoles(std::mutex& primary, std::mutex& auxiliary)
      : primary_(primary), auxiliary_(auxiliary), owns_(true) {
    primary_.lock();
  }

  ~TwoRoles() {
    if (owns_) {
      primary_.unlock();
    }
  }

  void unlock() {
    if (owns_) {
      auxiliary_.unlock();
    }
  }

 private:
  std::mutex& primary_;
  std::mutex& auxiliary_;
  bool owns_;
};

class WrongReceiverField {
 public:
  void auxiliary_release_then_take_bad(std::mutex& auxiliary) {
    TwoRoles g(m_, auxiliary);
    g.unlock();
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  std::mutex m_;
};

// lock() takes a member mutex, not the one an optional constructor takes
class OptionalSetup {
 public:
  OptionalSetup() = default;

  explicit OptionalSetup(std::mutex& setup) : setup_(&setup) { setup_->lock(); }

  ~OptionalSetup() {
    if (setup_) {
      setup_->unlock();
    }
  }

  void lock() { actual_.lock(); }

 private:
  std::mutex actual_;
  std::mutex* setup_ = nullptr;
};

class OptionalSetupCaller {
 public:
  void lock_then_take_bad(bool b) {
    if (b) {
      object_.lock();
      take(object_);
    }
  }

 private:
  static void take(OptionalSetup& object) { object.lock(); }

  OptionalSetup object_;
};

// a guard of two locks whose unlock() releases one of them
class __attribute__((scoped_lockable)) GuardOfTwo {
 public:
  GuardOfTwo(std::mutex& first, std::mutex& second)
      __attribute__((acquire_capability(first, second)))
      : first_(first), second_(second), owns_first_(true) {
    first_.lock();
    second_.lock();
  }

  ~GuardOfTwo() {
    if (owns_first_) {
      first_.unlock();
    }
  }

  void unlock() {
    if (owns_first_) {
      first_.unlock();
      owns_first_ = false;
    }
  }

 private:
  std::mutex& first_;
  std::mutex& second_;
  bool owns_first_;
};

class FirstReleasedSecondHeld {
 public:
  void first_released_second_retained_bad() {
    GuardOfTwo g(first_, second_);
    g.unlock();
    std::lock_guard<std::mutex> l(second_);
  }

 private:
  std::mutex first_;
  std::mutex second_;
};

// a guard whose flag can be cleared without unlocking, in every way below: unlock() then releases
// nothing and the mutex stays locked
class OpenFlagGuard {
 public:
  explicit OpenFlagGuard(std::mutex& m) : m_(m) { m_.lock(); }

  ~OpenFlagGuard() {
    if (owns_) {
      m_.unlock();
    }
  }

  void unlock() {
    if (owns_) {
      owns_ = false;
      m_.unlock();
    }
  }

  void lock() {
    if (!owns_) {
      m_.lock();
      owns_ = true;
    }
  }

  void disarm() { owns_ = false; }

  void disarm_deep() { disarm1(); }

  void disarm1() { disarm2(); }

  void disarm2() { disarm3(); }

  void disarm3() { disarm(); }

  void disarm_alias() {
    bool& alias = owns_;
    alias = false;
  }

  std::mutex& m_;
  bool owns_ = true;
};

class DirectMutation {
 public:
  void direct_mutation_bad() {
    OpenFlagGuard g(m_);
    g.owns_ = false;
    g.unlock();
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  std::mutex m_;
};

class AliasMutation {
 public:
  void alias_mutation_bad() {
    OpenFlagGuard g(m_);
    g.disarm_alias();
    g.unlock();
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  std::mutex m_;
};

class DeepMutation {
 public:
  void deep_mutation_bad() {
    OpenFlagGuard g(m_);
    g.disarm_deep();
    g.unlock();
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  std::mutex m_;
};

void disarm_from_helper(OpenFlagGuard& g) { g.disarm(); }

class ReferenceMutation {
 public:
  void reference_mutation_bad() {
    OpenFlagGuard g(m_);
    disarm_from_helper(g);
    g.unlock();
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  std::mutex m_;
};

// released on one branch, disarmed and still locked on the other
class ReleasedOrDisarmed {
 public:
  void released_or_disarmed_bad(bool release) {
    OpenFlagGuard g(m_);
    if (release) {
      g.unlock();
    } else {
      g.disarm();
    }
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  std::mutex m_;
};

class GuardModifier {
 public:
  virtual void disarm(bool&) {}
};

class IndirectMutationGuard {
 public:
  explicit IndirectMutationGuard(std::mutex& m) : m_(m) { m_.lock(); }

  ~IndirectMutationGuard() {
    if (owns_) {
      m_.unlock();
    }
  }

  void unlock() {
    if (owns_) {
      owns_ = false;
      m_.unlock();
    }
  }

  void disarm(GuardModifier& modifier) { modifier.disarm(owns_); }

 private:
  std::mutex& m_;
  bool owns_ = true;
};

class VirtualMutation {
 public:
  void virtual_mutation_bad(GuardModifier& modifier) {
    IndirectMutationGuard g(m_);
    g.disarm(modifier);
    g.unlock();
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  std::mutex m_;
};

void reset(OpenFlagGuard& g) {
  g.unlock();
  g.lock();
}

// the helper takes the lock back while another acquisition holds it
class ResetWithExternalHolder {
 public:
  void reset_with_external_holder_bad() {
    OpenFlagGuard g(m_);
    g.unlock();
    std::lock_guard<std::mutex> l(m_);
    reset(g);
  }

 private:
  std::mutex m_;
};

void twice(OpenFlagGuard& a, OpenFlagGuard& b) {
  a.lock();
  b.lock();
}

void nested_twice(OpenFlagGuard& g) { twice(g, g); }

// one guard passed as two arguments takes its lock once
class AliasedParameters {
 public:
  void same_guard_two_parameters_ok() {
    OpenFlagGuard g(m_);
    g.unlock();
    twice(g, g);
  }

 private:
  std::mutex m_;
};

class NestedAliasedParameters {
 public:
  void same_guard_two_nested_parameters_ok() {
    OpenFlagGuard g(m_);
    g.unlock();
    nested_twice(g);
  }

 private:
  std::mutex m_;
};

// the destructor and unlock() both test a second field: the release may not happen
class SharedPredicatesGuard {
 public:
  SharedPredicatesGuard(std::mutex& m, bool permit) : m_(m), permit_(permit) { m_.lock(); }

  ~SharedPredicatesGuard() {
    if (owns_ && permit_) {
      m_.unlock();
    }
  }

  void unlock() {
    if (owns_ && permit_) {
      owns_ = false;
      m_.unlock();
    }
  }

 private:
  std::mutex& m_;
  bool owns_ = true;
  bool permit_;
};

class SharedPredicates {
 public:
  void same_fields_still_partial_bad() {
    SharedPredicatesGuard g(m_, false);
    g.unlock();
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  std::mutex m_;
};

// unlock() releases only when the flag is clear
class InversePredicateGuard {
 public:
  explicit InversePredicateGuard(std::mutex& m) : m_(m) { m_.lock(); }

  ~InversePredicateGuard() {
    if (owns_) {
      m_.unlock();
    }
  }

  void unlock() {
    if (!owns_) {
      m_.unlock();
    }
  }

 private:
  std::mutex& m_;
  bool owns_ = true;
};

class InversePredicate {
 public:
  void inverse_predicate_bad() {
    InversePredicateGuard g(m_);
    g.unlock();
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  std::mutex m_;
};

// the constructor used takes another mutex and leaves the flag clear
class TwoLockRolesGuard {
 public:
  explicit TwoLockRolesGuard(std::mutex& actual) : actual_(actual), owns_(true) { actual_.lock(); }

  TwoLockRolesGuard(std::mutex& actual, std::mutex& setup) : actual_(actual) { setup.lock(); }

  ~TwoLockRolesGuard() {
    if (owns_) {
      actual_.unlock();
    }
  }

  void unlock() {
    if (owns_) {
      owns_ = false;
      actual_.unlock();
    }
  }

 private:
  std::mutex& actual_;
  bool owns_ = false;
};

class WrongConstructorLock {
 public:
  void setup_lock_still_held_bad() {
    TwoLockRolesGuard g(actual_, setup_);
    g.unlock();
    std::lock_guard<std::mutex> l(setup_);
  }

 private:
  std::mutex actual_;
  std::mutex setup_;
};

// unlock() releases unconditionally, lock() only when permitted
class GatedLockGuard {
 public:
  GatedLockGuard(std::mutex& m, bool permit) : m_(m), permit_(permit) { m_.lock(); }

  ~GatedLockGuard() {
    if (owns_ && permit_) {
      m_.unlock();
    }
  }

  void unlock() {
    m_.unlock();
    owns_ = false;
  }

  void lock() {
    if (!owns_ && permit_) {
      m_.lock();
      owns_ = true;
    }
  }

 private:
  std::mutex& m_;
  bool owns_ = true;
  bool permit_;
};

class DisabledRetake {
 public:
  void disabled_retake_ok() {
    GatedLockGuard g(m_, false);
    g.unlock();
    g.lock();
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  std::mutex m_;
};

// unlock() releases unconditionally; a guard passed twice to a callee taking it twice
class UnconditionalUnlockGuard {
 public:
  explicit UnconditionalUnlockGuard(std::mutex& m) : m_(m) { m_.lock(); }

  ~UnconditionalUnlockGuard() {
    if (owns_) {
      m_.unlock();
    }
  }

  void unlock() {
    m_.unlock();
    owns_ = false;
  }

  void lock() {
    if (!owns_) {
      m_.lock();
      owns_ = true;
    }
  }

 private:
  std::mutex& m_;
  bool owns_ = true;
};

void twice(UnconditionalUnlockGuard& a, UnconditionalUnlockGuard& b) {
  a.lock();
  b.lock();
}

void nested_twice(UnconditionalUnlockGuard& g) { twice(g, g); }

class AliasedParametersAndRelease {
 public:
  void same_guard_aliased_then_release_ok() {
    UnconditionalUnlockGuard g(m_);
    g.unlock();
    twice(g, g);
    g.unlock();
    std::lock_guard<std::mutex> l(m_);
  }

  void after_same_guard_aliased_ok() {
    same_guard_aliased_then_release_ok();
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  std::mutex m_;
};

class NestedAliasedParametersAndRelease {
 public:
  void same_guard_nested_then_release_ok() {
    UnconditionalUnlockGuard g(m_);
    g.unlock();
    nested_twice(g);
    g.unlock();
    std::lock_guard<std::mutex> l(m_);
  }

  void after_same_guard_nested_ok() {
    same_guard_nested_then_release_ok();
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  std::mutex m_;
};

} // namespace ownership_flag_guard
