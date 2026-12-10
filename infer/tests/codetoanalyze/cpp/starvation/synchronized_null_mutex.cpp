/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// a [folly::Synchronized] whose mutex provides no mutual exclusion must not create lock order
// edges, while one whose mutex we model must keep creating them, and so must a real mutex behind a
// wrapper class whose lock() keeps a lock on every path that returns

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

// the no-op mutex contributes no lock, so these two orders cannot deadlock
class NullMutexOrder {
 public:
  void sync_then_mutex_ok() {
    folly::LockedPtr<folly::Synchronized<Data, NullMutex>, void> guard(&data_);
    std::lock_guard<std::mutex> l(mutex_);
  }

  void mutex_then_sync_ok() {
    std::lock_guard<std::mutex> l(mutex_);
    folly::LockedPtr<folly::Synchronized<Data, NullMutex>, void> guard(&data_);
  }

 private:
  folly::Synchronized<Data, NullMutex> data_;
  std::mutex mutex_;
};

// the default mutex is [folly::SharedMutex], which we model, so the inversion still deadlocks
class DefaultMutexOrder {
 public:
  void sync_then_mutex_bad() {
    folly::LockedPtr<folly::Synchronized<Data>, void> guard(&data_);
    std::lock_guard<std::mutex> l(mutex_);
  }

  void mutex_then_sync_bad() {
    std::lock_guard<std::mutex> l(mutex_);
    folly::LockedPtr<folly::Synchronized<Data>, void> guard(&data_);
  }

 private:
  folly::Synchronized<Data> data_;
  std::mutex mutex_;
};

// a real mutex behind a wrapper class that has no lock model
template <class M>
struct WrappedMutex {
  void lock() { mutex_.lock(); }
  void unlock() { mutex_.unlock(); }
  M mutex_;
};

class WrappedMutexOrder {
 public:
  void sync_then_mutex_bad() {
    folly::LockedPtr<folly::Synchronized<Data, WrappedMutex<std::mutex>>, void> guard(&data_);
    std::lock_guard<std::mutex> l(mutex_);
  }

  void mutex_then_sync_bad() {
    std::lock_guard<std::mutex> l(mutex_);
    folly::LockedPtr<folly::Synchronized<Data, WrappedMutex<std::mutex>>, void> guard(&data_);
  }

 private:
  folly::Synchronized<Data, WrappedMutex<std::mutex>> data_;
  std::mutex mutex_;
};

// a named shared mutex that inherits its lock() from the wrapper
struct SharedMutexLike : WrappedMutex<std::shared_mutex> {};

class SharedMutexLikeOrder {
 public:
  void sync_then_mutex_bad() {
    folly::LockedPtr<folly::Synchronized<Data, SharedMutexLike>, void> guard(&data_);
    std::lock_guard<std::mutex> l(mutex_);
  }

  void mutex_then_sync_bad() {
    std::lock_guard<std::mutex> l(mutex_);
    folly::LockedPtr<folly::Synchronized<Data, SharedMutexLike>, void> guard(&data_);
  }

 private:
  folly::Synchronized<Data, SharedMutexLike> data_;
  std::mutex mutex_;
};

// a wrapper that tries the lock before waiting for it: the lock is held on both paths, but only
// the waiting path is an acquisition, which is enough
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

class TryFirstMutexOrder {
 public:
  void sync_then_mutex_bad() {
    folly::LockedPtr<folly::Synchronized<Data, TryFirstMutex<std::mutex>>, void> guard(&data_);
    std::lock_guard<std::mutex> l(mutex_);
  }

  void mutex_then_sync_bad() {
    std::lock_guard<std::mutex> l(mutex_);
    folly::LockedPtr<folly::Synchronized<Data, TryFirstMutex<std::mutex>>, void> guard(&data_);
  }

 private:
  folly::Synchronized<Data, TryFirstMutex<std::mutex>> data_;
  std::mutex mutex_;
};

// a contention detector: one atomic attempt that never waits, and a crash on contention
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

class DetectorMutexOrder {
 public:
  void sync_then_mutex_ok() {
    folly::LockedPtr<folly::Synchronized<Data, DetectorMutex<int>>, void> guard(&data_);
    std::lock_guard<std::mutex> l(mutex_);
  }

  void mutex_then_sync_ok() {
    std::lock_guard<std::mutex> l(mutex_);
    folly::LockedPtr<folly::Synchronized<Data, DetectorMutex<int>>, void> guard(&data_);
  }

 private:
  folly::Synchronized<Data, DetectorMutex<int>> data_;
  std::mutex mutex_;
};

void record_owner(const void* owner);

// the detector with out-of-line bookkeeping, inherited by a named mutex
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

class SentinelMutexOrder {
 public:
  void sync_then_mutex_ok() {
    folly::LockedPtr<folly::Synchronized<Data, SentinelMutex>, void> guard(&data_);
    std::lock_guard<std::mutex> l(mutex_);
  }

  void mutex_then_sync_ok() {
    std::lock_guard<std::mutex> l(mutex_);
    folly::LockedPtr<folly::Synchronized<Data, SentinelMutex>, void> guard(&data_);
  }

 private:
  folly::Synchronized<Data, SentinelMutex> data_;
  std::mutex mutex_;
};

// the wrapped mutexes taken in one order only: no inversion
class WrappedMutexSameOrder {
 public:
  void sync_then_mutex_ok() {
    folly::LockedPtr<folly::Synchronized<Data, WrappedMutex<std::mutex>>, void> guard(&data_);
    std::lock_guard<std::mutex> l(mutex_);
  }

  void sync_then_mutex_again_ok() {
    folly::LockedPtr<folly::Synchronized<Data, WrappedMutex<std::mutex>>, void> guard(&data_);
    std::lock_guard<std::mutex> l(mutex_);
  }

 private:
  folly::Synchronized<Data, WrappedMutex<std::mutex>> data_;
  std::mutex mutex_;
};

class SharedMutexLikeSameOrder {
 public:
  void sync_then_mutex_ok() {
    folly::LockedPtr<folly::Synchronized<Data, SharedMutexLike>, void> guard(&data_);
    std::lock_guard<std::mutex> l(mutex_);
  }

  void sync_then_mutex_again_ok() {
    folly::LockedPtr<folly::Synchronized<Data, SharedMutexLike>, void> guard(&data_);
    std::lock_guard<std::mutex> l(mutex_);
  }

 private:
  folly::Synchronized<Data, SharedMutexLike> data_;
  std::mutex mutex_;
};

class TryFirstMutexSameOrder {
 public:
  void sync_then_mutex_ok() {
    folly::LockedPtr<folly::Synchronized<Data, TryFirstMutex<std::mutex>>, void> guard(&data_);
    std::lock_guard<std::mutex> l(mutex_);
  }

  void sync_then_mutex_again_ok() {
    folly::LockedPtr<folly::Synchronized<Data, TryFirstMutex<std::mutex>>, void> guard(&data_);
    std::lock_guard<std::mutex> l(mutex_);
  }

 private:
  folly::Synchronized<Data, TryFirstMutex<std::mutex>> data_;
  std::mutex mutex_;
};

// lock() takes and releases a mutex of its own before returning, so the guard holds nothing: the
// only nested order is mutex_ then probe_, and there is no inversion
struct TransientMutex {
  void lock() { std::lock_guard<std::mutex> l(probe_); }
  void unlock() {}
  std::mutex probe_;
};

class TransientMutexOrder {
 public:
  void sync_then_mutex_ok() {
    folly::LockedPtr<folly::Synchronized<Data, TransientMutex>, void> guard(&data_);
    std::lock_guard<std::mutex> l(mutex_);
  }

  void mutex_then_sync_ok() {
    std::lock_guard<std::mutex> l(mutex_);
    folly::LockedPtr<folly::Synchronized<Data, TransientMutex>, void> guard(&data_);
  }

 private:
  folly::Synchronized<Data, TransientMutex> data_;
  std::mutex mutex_;
};

// the wrapper's inner mutex taken through the guard and directly, in opposite orders
struct AliasMutex {
  void lock() { inner_.lock(); }
  void unlock() { inner_.unlock(); }
  std::mutex inner_;
};

class MixedOrder {
 public:
  void sync_then_mutex_bad() {
    folly::LockedPtr<folly::Synchronized<Data, AliasMutex>, void> guard(&data_);
    std::lock_guard<std::mutex> l(mutex_);
  }

  void mutex_then_inner_bad() {
    std::lock_guard<std::mutex> l(mutex_);
    std::lock_guard<std::mutex> inner(data_.mutex_.inner_);
  }

 private:
  folly::Synchronized<Data, AliasMutex> data_;
  std::mutex mutex_;
};

// a mutex whose lock() is not defined anywhere: nothing proves that it locks, so no order
struct ExternalMutex {
  void lock();
  void unlock();
};

class ExternalMutexOrder {
 public:
  void sync_then_mutex_ok() {
    folly::LockedPtr<folly::Synchronized<Data, ExternalMutex>, void> guard(&data_);
    std::lock_guard<std::mutex> l(mutex_);
  }

  void mutex_then_sync_ok() {
    std::lock_guard<std::mutex> l(mutex_);
    folly::LockedPtr<folly::Synchronized<Data, ExternalMutex>, void> guard(&data_);
  }

 private:
  folly::Synchronized<Data, ExternalMutex> data_;
  std::mutex mutex_;
};

// a no-op mutex defined in another file (synchronized_null_mutex_noop.cpp)
class OutOfLineNoopOrder {
 public:
  void sync_then_mutex_ok() {
    folly::LockedPtr<folly::Synchronized<Data, OutOfLineNoopMutex>, void> guard(&data_);
    std::lock_guard<std::mutex> l(mutex_);
  }

  void mutex_then_sync_ok() {
    std::lock_guard<std::mutex> l(mutex_);
    folly::LockedPtr<folly::Synchronized<Data, OutOfLineNoopMutex>, void> guard(&data_);
  }

 private:
  folly::Synchronized<Data, OutOfLineNoopMutex> data_;
  std::mutex mutex_;
};

} // namespace synchronized_null_mutex
