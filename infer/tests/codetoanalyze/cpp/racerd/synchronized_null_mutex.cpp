/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// [folly::LockedPtr] is a built-in guard, but what it locks is the mutex of the
// [folly::Synchronized] it points into. A mutex we have no lock model for may provide no mutual
// exclusion at all, so the guard must not make the data it returns look protected. It may also be
// a real lock behind a wrapper class, so the guard counts when its constructor keeps a lock on
// every path that returns.

#include <mutex>
#include <shared_mutex>

#include "synchronized_null_mutex_noop.h"

namespace folly {

template <class SynchronizedType, class LockPolicy>
class LockedPtr {
 public:
  explicit LockedPtr(SynchronizedType* parent) : parent_(parent) {
    parent_->mutex_.lock();
  }
  ~LockedPtr() { parent_->mutex_.unlock(); }

 private:
  SynchronizedType* parent_;
};

class SharedMutex {
 public:
  void lock() {}
  void unlock() {}
};

template <class T, class Mutex = SharedMutex>
struct Synchronized {
  using WLockedPtr = LockedPtr<Synchronized, void>;
  WLockedPtr wlock() { return WLockedPtr(this); }
  T datum_;
  Mutex mutex_;
};

} // namespace folly

namespace synchronized_null_mutex {

// no mutual exclusion at all
struct NullMutex {
  void lock() {}
  void unlock() {}
};

struct Data {
  int value;
};

// the mutex is a no-op, so nothing here is protected and the unsynchronised read of the same
// field from an unlocked method is not a race report, because there is no lock to be
// inconsistent with
class NullMutexHolder {
 public:
  void set_ok(int v) {
    auto locked = data_.wlock();
    data_.datum_.value = v;
  }

  int get_ok() { return data_.datum_.value; }

 private:
  folly::Synchronized<Data, NullMutex> data_;
};

// the default mutex is [folly::SharedMutex], which we do model: unchanged, still a race
class DefaultMutexHolder {
 public:
  void set(int v) {
    auto locked = data_.wlock();
    data_.datum_.value = v;
  }

  int get_bad() { return data_.datum_.value; }

 private:
  folly::Synchronized<Data> data_;
};

// an explicit [std::mutex], which we also model: unchanged, still a race
class StdMutexHolder {
 public:
  void set(int v) {
    auto locked = data_.wlock();
    data_.datum_.value = v;
  }

  int get_bad() { return data_.datum_.value; }

 private:
  folly::Synchronized<Data, std::mutex> data_;
};

// a real mutex with a lock model keeps protecting its data
class ProtectedHolder {
 public:
  void set_ok(int v) {
    std::lock_guard<std::mutex> l(mutex_);
    value_ = v;
  }

  int get_ok() {
    std::lock_guard<std::mutex> l(mutex_);
    return value_;
  }

 private:
  std::mutex mutex_;
  int value_;
};

// A mutex of the standard library that the lock models know is a real lock, so the guard
// counts and the unsynchronised read is a race.
class SharedTimedMutexHolder {
 public:
  void set_ok(int v) {
    auto locked = data_.wlock();
    data_.datum_.value = v;
  }
  int get_bad() { return data_.datum_.value; }

 private:
  folly::Synchronized<Data, std::shared_timed_mutex> data_;
};

// a real mutex behind a wrapper class that has no lock model
template <class M>
struct WrappedMutex {
  void lock() { mutex_.lock(); }
  void unlock() { mutex_.unlock(); }
  M mutex_;
};

// the wrapper's lock() holds the std::mutex when it returns, so the guard counts
class WrappedMutexHolder {
 public:
  void set(int v) {
    auto locked = data_.wlock();
    data_.datum_.value = v;
  }
  int get_bad() { return data_.datum_.value; }
  int get_locked_ok() {
    auto locked = data_.wlock();
    return data_.datum_.value;
  }

 private:
  folly::Synchronized<Data, WrappedMutex<std::mutex>> data_;
};

// a named shared mutex that inherits its lock() from the wrapper
struct SharedMutexLike : WrappedMutex<std::shared_mutex> {};

class SharedMutexLikeHolder {
 public:
  void set(int v) {
    auto locked = data_.wlock();
    data_.datum_.value = v;
  }
  int get_bad() { return data_.datum_.value; }
  int get_locked_ok() {
    auto locked = data_.wlock();
    return data_.datum_.value;
  }

 private:
  folly::Synchronized<Data, SharedMutexLike> data_;
};

// a wrapper that tries the lock before waiting for it holds the lock on both paths
template <class M>
struct TryFirstMutex {
  void lock() {
    if (mutex_.try_lock()) {
      return;
    }
    mutex_.lock();
  }
  void unlock() { mutex_.unlock(); }
  M mutex_;
};

class TryFirstMutexHolder {
 public:
  void set(int v) {
    auto locked = data_.wlock();
    data_.datum_.value = v;
  }
  int get_bad() { return data_.datum_.value; }
  int get_locked_ok() {
    auto locked = data_.wlock();
    return data_.datum_.value;
  }

 private:
  folly::Synchronized<Data, TryFirstMutex<std::mutex>> data_;
};

// a contention detector: one atomic attempt that never waits, and a crash on contention, so its
// lock() holds no lock and the guard protects nothing
template <class Flag>
struct DetectorMutex {
  void lock() {
    Flag expected = 0;
    if (!__atomic_compare_exchange_n(
            &bits_, &expected, 1, false, __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE)) {
      __builtin_trap();
    }
  }
  void unlock() { __atomic_store_n(&bits_, 0, __ATOMIC_RELEASE); }
  Flag bits_ = 0;
};

class DetectorMutexHolder {
 public:
  void set_ok(int v) {
    auto locked = data_.wlock();
    data_.datum_.value = v;
  }
  int get_ok() { return data_.datum_.value; }

 private:
  folly::Synchronized<Data, DetectorMutex<int>> data_;
};

void record_owner(const void* owner);

// the same detector with out-of-line bookkeeping, inherited by a named mutex: the unknown call
// does not make its lock() hold a lock
template <class Flag>
struct OwnerCheck {
  void lock() {
    Flag expected = 0;
    if (!__atomic_compare_exchange_n(
            &bits_, &expected, 1, false, __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE)) {
      __builtin_trap();
    }
    record_owner(this);
  }
  void unlock() { __atomic_store_n(&bits_, 0, __ATOMIC_RELEASE); }
  Flag bits_ = 0;
};

struct SentinelMutex : OwnerCheck<int> {};

class SentinelMutexHolder {
 public:
  void set_ok(int v) {
    auto locked = data_.wlock();
    data_.datum_.value = v;
  }
  int get_ok() { return data_.datum_.value; }

 private:
  folly::Synchronized<Data, SentinelMutex> data_;
};

// a mutex whose lock() is not defined anywhere: nothing proves that it locks, so the guard
// protects nothing, and if it is a real lock the race is missed
struct ExternalMutex {
  void lock();
  void unlock();
};

class ExternalMutexHolder {
 public:
  void set(int v) {
    auto locked = data_.wlock();
    data_.datum_.value = v;
  }
  int FN_get_bad() { return data_.datum_.value; }

 private:
  folly::Synchronized<Data, ExternalMutex> data_;
};

// whatever the undefined mutex does, it is not the lock the writer holds: still a race
class ExternalMutexRace {
 public:
  void write(int v) {
    std::lock_guard<std::mutex> l(other_);
    data_.datum_.value = v;
  }
  int read_bad() {
    auto locked = data_.wlock();
    return data_.datum_.value;
  }

 private:
  folly::Synchronized<Data, ExternalMutex> data_;
  std::mutex other_;
};

// a no-op mutex defined in another file (synchronized_null_mutex_noop.cpp): its lock() keeps no
// lock, so the guard protects nothing
class OutOfLineNoopHolder {
 public:
  void set_ok(int v) {
    auto locked = data_.wlock();
    data_.datum_.value = v;
  }
  int get_ok() { return data_.datum_.value; }

 private:
  folly::Synchronized<Data, OutOfLineNoopMutex> data_;
};

class OutOfLineNoopRace {
 public:
  void write(int v) {
    std::lock_guard<std::mutex> l(other_);
    data_.datum_.value = v;
  }
  int read_bad() {
    auto locked = data_.wlock();
    return data_.datum_.value;
  }

 private:
  folly::Synchronized<Data, OutOfLineNoopMutex> data_;
  std::mutex other_;
};

// a mutex that locks only when enabled may return without a lock, so the guard does not protect
// the read from the writer, which holds the real mutex
struct ConditionalMutex {
  void lock() {
    if (enabled_) {
      real_.lock();
    }
  }
  void unlock() {
    if (enabled_) {
      real_.unlock();
    }
  }
  std::mutex real_;
  bool enabled_ = false;
};

class ConditionalMutexRace {
 public:
  void write(int v) {
    std::lock_guard<std::mutex> l(data_.mutex_.real_);
    data_.datum_.value = v;
  }
  int read_bad() {
    auto locked = data_.wlock();
    return data_.datum_.value;
  }

 private:
  folly::Synchronized<Data, ConditionalMutex> data_;
};

// the guard calls the real lock(), whatever other overloads are declared and in which order
struct OverloadedMutex {
  void lock(int) {}
  void lock() { real_.lock(); }
  void unlock() { real_.unlock(); }
  std::mutex real_;
};

class OverloadedMutexHolder {
 public:
  void set(int v) {
    data_.mutex_.lock(1);
    auto locked = data_.wlock();
    data_.datum_.value = v;
  }
  int get_bad() { return data_.datum_.value; }

 private:
  folly::Synchronized<Data, OverloadedMutex> data_;
};

struct OverloadedMutexOtherOrder {
  void lock() { real_.lock(); }
  void lock(int) {}
  void unlock() { real_.unlock(); }
  std::mutex real_;
};

class OverloadedMutexOtherOrderHolder {
 public:
  void set(int v) {
    data_.mutex_.lock(1);
    auto locked = data_.wlock();
    data_.datum_.value = v;
  }
  int get_bad() { return data_.datum_.value; }

 private:
  folly::Synchronized<Data, OverloadedMutexOtherOrder> data_;
};

} // namespace synchronized_null_mutex
