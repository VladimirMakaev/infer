/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>

namespace wrapper_lock_use {

class MutexAdapter {
  std::mutex mutex_;

 public:
  void lock() { mutex_.lock(); }
  void unlock() { mutex_.unlock(); }
};

template <typename Mutex>
class AdapterGuard {
  Mutex& mutex_;

 public:
  explicit AdapterGuard(Mutex& mutex) : mutex_(mutex) { mutex_.lock(); }
  ~AdapterGuard() { mutex_.unlock(); }
};

class UserGuard {
  MutexAdapter& mutex_;

  static void acquire(MutexAdapter& mutex) { mutex.lock(); }

 public:
  explicit UserGuard(MutexAdapter& mutex) : mutex_(mutex) { acquire(mutex_); }
  ~UserGuard() { mutex_.unlock(); }
};

class StandardGuard {
  std::mutex mutex_;
  int value_{0};

 public:
  void write() {
    std::lock_guard<std::mutex> guard(mutex_);
    ++value_;
  }
  int read_bad() { return value_; }
  int read_ok() {
    std::lock_guard<std::mutex> guard(mutex_);
    return value_;
  }
};

class AdaptedGuard {
  MutexAdapter mutex_;
  int value_{0};

 public:
  void write() {
    AdapterGuard<MutexAdapter> guard(mutex_);
    ++value_;
  }
  int read_bad() { return value_; }
  int read_ok() {
    AdapterGuard<MutexAdapter> guard(mutex_);
    return value_;
  }
};

class DelegatedGuard {
  MutexAdapter mutex_;
  int value_{0};

 public:
  void write() {
    UserGuard guard(mutex_);
    ++value_;
  }
  int read_bad() { return value_; }
  int read_ok() {
    UserGuard guard(mutex_);
    return value_;
  }
};

class BalancedHelper {
  MutexAdapter mutex_;
  int value_{0};

  void protected_write() {
    AdapterGuard<MutexAdapter> guard(mutex_);
    ++value_;
  }
  int protected_read() {
    AdapterGuard<MutexAdapter> guard(mutex_);
    return value_;
  }

 public:
  void write() { protected_write(); }
  int read_bad() { return value_; }
  int read_ok() { return protected_read(); }
};

void owned_object_ok() {
  AdaptedGuard value;
  value.write();
  value.read_bad();
}

// Positive control: lock() and unlock() of a modelled mutex, called directly.
class DirectMutex {
  std::mutex mutex_;
  int value_{0};

 public:
  void write() {
    mutex_.lock();
    ++value_;
    mutex_.unlock();
  }
  int read_bad() { return value_; }
  int read_ok() {
    mutex_.lock();
    int value = value_;
    mutex_.unlock();
    return value;
  }
};

// lock() and unlock() of a mutex wrapper are defined in the code and have no model, so their lock
// effect reaches the caller through their summaries only.
class DirectAdapter {
  MutexAdapter mutex_;
  int value_{0};

 public:
  void write() {
    mutex_.lock();
    ++value_;
    mutex_.unlock();
  }
  int read_bad() { return value_; }
  int read_ok() {
    mutex_.lock();
    int value = value_;
    mutex_.unlock();
    return value;
  }
};

// The same wrapper with clang thread safety attributes on its defined lock() and unlock().
class __attribute__((capability("mutex"))) AnnotatedMutex {
  std::mutex mutex_;

 public:
  void lock() __attribute__((acquire_capability())) { mutex_.lock(); }
  void unlock() __attribute__((release_capability())) { mutex_.unlock(); }
};

class DirectAnnotated {
  AnnotatedMutex mutex_;
  int value_{0};

 public:
  void write() {
    mutex_.lock();
    ++value_;
    mutex_.unlock();
  }
  int read_bad() { return value_; }
  int read_ok() {
    mutex_.lock();
    int value = value_;
    mutex_.unlock();
    return value;
  }
};

// Private helpers that return holding the lock, or having released it.
class LockHelpers {
  std::mutex mutex_;
  int value_{0};

  void acquire() { mutex_.lock(); }
  void release() { mutex_.unlock(); }

 public:
  void write() {
    acquire();
    ++value_;
    release();
  }
  int read_bad() { return value_; }
  int read_ok() {
    acquire();
    int value = value_;
    release();
    return value;
  }
};

void owned_direct_adapter_ok() {
  DirectAdapter value;
  value.write();
  value.read_bad();
}

void lock_mutex(std::mutex& mutex) { mutex.lock(); }
void unlock_mutex(std::mutex& mutex) { mutex.unlock(); }

// Lock functions applied to a member mutex.
class MemberMutexFunctions {
  std::mutex mutex_;
  int value_{0};

 public:
  void write() {
    lock_mutex(mutex_);
    ++value_;
    unlock_mutex(mutex_);
  }
  int read_bad() { return value_; }
};

// The same lock functions applied to a local mutex serialize nothing between calls.
class LocalMutexFunctions {
  int value_{0};

 public:
  void write() {
    std::mutex local;
    lock_mutex(local);
    ++value_;
    unlock_mutex(local);
  }
  int read_ok() { return value_; }
};

// The helper locks and unlocks a member mutex, then locks the local mutex of its caller: only the
// local mutex is behind its net effect.
class BalancedThenLocal {
  std::mutex mutex_;
  int value_{0};

  void touch_then_lock(std::mutex& local) {
    mutex_.lock();
    mutex_.unlock();
    local.lock();
  }

 public:
  void write() {
    std::mutex local;
    touch_then_lock(local);
    ++value_;
    unlock_mutex(local);
  }
  int read_ok() { return value_; }
};

// Both formals alias the member mutex at the call: only the local mutex stays held.
void lock_unlock_lock(std::mutex& first, std::mutex& second, std::mutex& local) {
  first.lock();
  second.unlock();
  local.lock();
}

class AliasedFormals {
  std::mutex mutex_;
  int value_{0};

 public:
  void write() {
    std::mutex local;
    lock_unlock_lock(mutex_, mutex_, local);
    ++value_;
    unlock_mutex(local);
  }
  int read_ok() { return value_; }
};

// The member mutex is locked and unlocked under the same condition: only the local one stays held.
void maybe_touch_then_lock(std::mutex& member, std::mutex& local, bool touch) {
  if (touch) {
    member.lock();
  }
  if (touch) {
    member.unlock();
  }
  local.lock();
}

class ConditionalTouch {
  std::mutex mutex_;
  int value_{0};

 public:
  void write(bool touch) {
    std::mutex local;
    maybe_touch_then_lock(mutex_, local, touch);
    ++value_;
    unlock_mutex(local);
  }
  int read_ok() { return value_; }
};

// The formal is overwritten with another mutex before it is locked.
void lock_reassigned(std::mutex* apparent, std::mutex* other) {
  apparent = other;
  apparent->lock();
}

class ReassignedFormal {
  std::mutex mutex_;
  int value_{0};

 public:
  void write() {
    std::mutex local;
    lock_reassigned(&mutex_, &local);
    ++value_;
    unlock_mutex(local);
  }
  int read_ok() { return value_; }
};

// The lock functions reach a local mutex through a local pointer.
class LocalPointer {
  int value_{0};

 public:
  void write() {
    std::mutex local;
    std::mutex* pointer = &local;
    lock_mutex(*pointer);
    ++value_;
    unlock_mutex(*pointer);
  }
  int read_ok() { return value_; }
};

// A standard guard placed in member storage over a local mutex, then destroyed by a helper.
using Guard = std::unique_lock<std::mutex>;

union GuardSlot {
  Guard guard;
  GuardSlot() {}
  ~GuardSlot() {}
};

void make_guard(GuardSlot& slot, std::mutex& mutex) { new (&slot.guard) Guard(mutex); }
void destroy_guard(GuardSlot& slot) { slot.guard.~Guard(); }

class GuardInMemberStorage {
  GuardSlot slot_;
  int value_{0};

 public:
  void write() {
    std::mutex local;
    make_guard(slot_, local);
    ++value_;
    destroy_guard(slot_);
  }
  int read_ok() { return value_; }
};

// Known limitation: a helper with more than one lock operation gives no evidence, even when they
// all concern the same member mutex.
void lock_twice_unlock_once(std::recursive_mutex& mutex) {
  mutex.lock();
  mutex.lock();
  mutex.unlock();
}

class UnlockOnDestruction {
  std::recursive_mutex& mutex_;

 public:
  explicit UnlockOnDestruction(std::recursive_mutex& mutex) : mutex_(mutex) {}
  ~UnlockOnDestruction() { mutex_.unlock(); }
};

class RecursiveHelper {
  std::recursive_mutex mutex_;
  int value_{0};

 public:
  void write() {
    lock_twice_unlock_once(mutex_);
    UnlockOnDestruction unlock(mutex_);
    ++value_;
  }
  int FN_read_bad() { return value_; }
};

// The member mutex is locked on one path only, and the caller takes the path that does not lock.
void lock_if(std::mutex& mutex, bool really) {
  if (really) {
    mutex.lock();
  }
}

class ConditionalLock {
  std::mutex mutex_;
  int value_{0};

 public:
  void write() {
    std::mutex local;
    lock_if(mutex_, false);
    lock_mutex(local);
    ++value_;
    unlock_mutex(local);
  }
  int read_ok() { return value_; }
};

// The helper locks a mutex in a new object that it stores in the caller's member.
struct MutexBox {
  std::mutex mutex;
};

struct BoxHolder {
  MutexBox* box;
};

void lock_new_box(BoxHolder* holder) {
  holder->box = new MutexBox;
  holder->box->mutex.lock();
}

class ReassignedField {
  BoxHolder holder_;
  int value_{0};

 public:
  void write() {
    lock_new_box(&holder_);
    ++value_;
    unlock_mutex(holder_.box->mutex);
  }
  int read_ok() { return value_; }
};

// The helper locks the member mutex and releases it through a guard that adopts it: balanced.
void lock_then_adopt(std::mutex& mutex) {
  mutex.lock();
  std::lock_guard<std::mutex> adopted(mutex, std::adopt_lock);
}

class AdoptedRelease {
  std::mutex mutex_;
  int value_{0};

 public:
  void write() {
    std::mutex local;
    lock_then_adopt(mutex_);
    lock_mutex(local);
    ++value_;
    unlock_mutex(local);
  }
  int read_ok() { return value_; }
};

// Known limitation: a helper that also uses a guard gives no evidence, although it returns
// holding the member mutex; guards stay with the guard identity proof.
void lock_with_scoped_guard(std::mutex& member, std::mutex& other) {
  member.lock();
  std::lock_guard<std::mutex> scoped(other);
}

class UnlockMutexOnDestruction {
  std::mutex& mutex_;

 public:
  explicit UnlockMutexOnDestruction(std::mutex& mutex) : mutex_(mutex) {}
  ~UnlockMutexOnDestruction() { mutex_.unlock(); }
};

class LockWithGuardHelper {
  std::mutex mutex_;
  std::mutex other_;
  int value_{0};

 public:
  void write() {
    lock_with_scoped_guard(mutex_, other_);
    UnlockMutexOnDestruction release(mutex_);
    ++value_;
  }
  int FN_read_bad() { return value_; }
};

} // namespace wrapper_lock_use
