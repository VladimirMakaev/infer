/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>
#include <utility>

// modelled lock types, declared only
namespace apache {
namespace thrift {
namespace concurrency {
class Mutex {
 public:
  void lock() const;
  void unlock() const;
};

class Monitor {
 public:
  explicit Monitor(Mutex* mutex); // a lock built over another lock
  ~Monitor();
  void lock() const;
  void unlock() const;
};
} // namespace concurrency
} // namespace thrift
} // namespace apache

namespace uncaptured_guard {

class CapturedGuard {
  std::mutex& mutex_;

 public:
  explicit CapturedGuard(std::mutex& m) : mutex_(m) { mutex_.lock(); }
  ~CapturedGuard() { mutex_.unlock(); }
};

// the same guard, implemented in a translation unit that is not captured
class UncapturedGuard {
  std::mutex* mutex_;

 public:
  UncapturedGuard(); // holds no mutex
  explicit UncapturedGuard(std::mutex& m);
  ~UncapturedGuard();
};

class UncapturedPointerGuard {
  std::mutex* mutex_;

 public:
  explicit UncapturedPointerGuard(std::mutex* m);
  ~UncapturedPointerGuard();
};

class CapturedWriteUncapturedRead {
  std::mutex mutex_;
  bool flag_ = false;

 public:
  void write() {
    CapturedGuard guard(mutex_);
    flag_ = true;
  }

  bool uncaptured_guard_read_ok() {
    UncapturedGuard guard(mutex_);
    return flag_;
  }
};

class PointerGuardRead {
  std::mutex mutex_;
  bool flag_ = false;

 public:
  void write() {
    CapturedGuard guard(mutex_);
    flag_ = true;
  }

  bool uncaptured_pointer_guard_read_ok() {
    UncapturedPointerGuard guard(&mutex_);
    return flag_;
  }
};

class CapturedGuardControl {
  std::mutex mutex_;
  int value_ = 0;

 public:
  void write() {
    CapturedGuard guard(mutex_);
    value_ = 1;
  }

  int unprotected_read_bad() { return value_; }
};

class UncapturedGuardOnly {
  std::mutex mutex_;
  int value_ = 0;

 public:
  void write() {
    UncapturedGuard guard(mutex_);
    value_ = 1;
  }

  int unprotected_read_bad() { return value_; }
};

// the destructor releases: the second read is unprotected
class ReadAfterGuardScope {
  std::mutex mutex_;
  int value_ = 0;

 public:
  void write() {
    CapturedGuard guard(mutex_);
    value_ = 1;
  }

  int read_after_scope_bad() {
    int inside;
    {
      UncapturedGuard guard(mutex_);
      inside = value_;
    }
    return inside + value_;
  }
};

// only a guard built here with the mutex releases: an empty one does not end the locked region
class EmptyGuardInsideLock {
  std::mutex mutex_;
  int value_ = 0;

 public:
  void write() {
    CapturedGuard guard(mutex_);
    value_ = 1;
  }

  int empty_guard_read_ok() {
    CapturedGuard guard(mutex_);
    { UncapturedGuard empty; }
    return value_;
  }
};

// a constructor with any other parameter may not lock: no effect
class UncapturedTryGuard {
  std::mutex& mutex_;

 public:
  UncapturedTryGuard(std::mutex& m, std::try_to_lock_t);
  ~UncapturedTryGuard();
};

class UncapturedTwoLockGuard {
  std::mutex& first_;
  std::mutex& second_;

 public:
  UncapturedTwoLockGuard(std::mutex& first, std::mutex& second);
  ~UncapturedTwoLockGuard();
};

class OtherConstructorsRead {
  std::mutex mutex_;
  std::mutex other_;
  int value_ = 0;

 public:
  void write() {
    CapturedGuard guard(mutex_);
    value_ = 1;
  }

  int try_guard_read_bad() {
    UncapturedTryGuard guard(mutex_, std::try_to_lock);
    return value_;
  }

  int two_lock_guard_read_bad() {
    UncapturedTwoLockGuard guard(mutex_, other_);
    return value_;
  }
};

// a release the procedure cannot see may come before the destructor: no effect
class UncapturedReleasableGuard {
  std::mutex* mutex_;

 public:
  explicit UncapturedReleasableGuard(std::mutex& m);
  UncapturedReleasableGuard(UncapturedReleasableGuard&& other);
  ~UncapturedReleasableGuard();
  void unlock();
};

void release_guard(UncapturedReleasableGuard& guard);

class EarlyRelease {
  std::mutex mutex_;
  int value_ = 0;

 public:
  void write() {
    CapturedGuard guard(mutex_);
    value_ = 1;
  }

  int read_after_unlock_bad() {
    UncapturedReleasableGuard guard(mutex_);
    guard.unlock();
    return value_;
  }

  int read_after_moved_guard_bad() {
    UncapturedReleasableGuard guard(mutex_);
    { UncapturedReleasableGuard inner(std::move(guard)); }
    return value_;
  }

  int read_after_helper_release_bad() {
    UncapturedReleasableGuard guard(mutex_);
    release_guard(guard);
    return value_;
  }
};

// without a destructor the lock would stay held to the exit and in every caller: no effect
class UncapturedNoDestructor {
  std::mutex& mutex_;

 public:
  explicit UncapturedNoDestructor(std::mutex& m);
};

class NoDestructorRead {
  std::mutex mutex_;
  int value_ = 0;

 public:
  void write() {
    CapturedGuard guard(mutex_);
    value_ = 1;
  }

  int read_after_object_scope_bad() {
    { UncapturedNoDestructor object(mutex_); }
    return value_;
  }
};

class NoDestructorHelper {
  std::mutex other_;

 public:
  void use() { UncapturedNoDestructor object(other_); }
};

class CallerRead {
  std::mutex mutex_;
  NoDestructorHelper helper_;
  int value_ = 0;

 public:
  void write() {
    CapturedGuard guard(mutex_);
    value_ = 1;
  }

  int read_after_call_bad() {
    helper_.use();
    return value_;
  }
};

// a lock built from another lock is not a guard: no effect
class LockObjectRead {
  std::mutex mutex_;
  apache::thrift::concurrency::Mutex inner_;
  int value_ = 0;

 public:
  void write() {
    CapturedGuard guard(mutex_);
    value_ = 1;
  }

  int lock_object_read_bad() {
    apache::thrift::concurrency::Monitor monitor(&inner_);
    return value_;
  }
};

// a temporary may be destroyed on some paths only (a short-circuit operand): no effect
class ShortCircuitTemporary {
  std::mutex mutex_;
  int value_ = 0;

 public:
  void write() {
    CapturedGuard guard(mutex_);
    value_ = 1;
  }

  int read_after_short_circuit_bad(bool b) {
    bool ok = b && (UncapturedGuard{mutex_}, true);
    int v = value_;
    return ok ? v : 0;
  }
};

class ShortCircuitHelper {
  std::mutex other_;

 public:
  bool use(bool b) { return b && (UncapturedGuard{other_}, true); }
};

class ShortCircuitCaller {
  std::mutex mutex_;
  ShortCircuitHelper helper_;
  int value_ = 0;

 public:
  void write() {
    CapturedGuard guard(mutex_);
    value_ = 1;
  }

  int read_after_short_circuit_call_bad(bool b) {
    bool ok = helper_.use(b);
    int v = value_;
    return ok ? v : 0;
  }
};

// takes a reference to something that is not a lock: no effect
class UncapturedTracer {
  int& counter_;

 public:
  explicit UncapturedTracer(int& counter);
  ~UncapturedTracer();
};

class TracerRead {
  std::mutex mutex_;
  int counter_ = 0;
  int value_ = 0;

 public:
  void write() {
    CapturedGuard guard(mutex_);
    value_ = 1;
  }

  int tracer_read_bad() {
    UncapturedTracer tracer(counter_);
    return value_;
  }
};

// stores the mutex without locking it, which cannot be told from a guard without its body
class UncapturedMutexHolder {
  std::mutex& mutex_;

 public:
  explicit UncapturedMutexHolder(std::mutex& m);
  ~UncapturedMutexHolder();
};

class HolderRead {
  std::mutex mutex_;
  int value_ = 0;

 public:
  void write() {
    CapturedGuard guard(mutex_);
    value_ = 1;
  }

  int FN_holder_read_bad() {
    UncapturedMutexHolder holder(mutex_);
    return value_;
  }
};

} // namespace uncaptured_guard
