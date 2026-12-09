/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The read and write locks of a [pthread_rwlock_t], taken directly or with the
// try and timed forms, which return zero on success.

#include <mutex>
#include <pthread.h>
#include <time.h>

namespace pthread_rwlock {

class ReadAndWriteLocks {
 public:
  void write_ok(int v) {
    pthread_rwlock_wrlock(&lock_);
    value_ = v;
    pthread_rwlock_unlock(&lock_);
  }
  int read_shared_ok() {
    pthread_rwlock_rdlock(&lock_);
    int value = value_;
    pthread_rwlock_unlock(&lock_);
    return value;
  }
  int read_unlocked_bad() { return value_; }
  int read_after_unlock_bad() {
    pthread_rwlock_rdlock(&lock_);
    pthread_rwlock_unlock(&lock_);
    return value_;
  }

 private:
  pthread_rwlock_t lock_;
  int value_ = 0;
};

// Writers are also serialised by a mutex, so the write was already seen as
// protected and both reads were reported.
class MutexAndWriteLock {
 public:
  void write_ok(int v) {
    std::lock_guard<std::mutex> guard(writers_);
    pthread_rwlock_wrlock(&lock_);
    value_ = v;
    pthread_rwlock_unlock(&lock_);
  }
  int read_shared_ok() {
    pthread_rwlock_rdlock(&lock_);
    int value = value_;
    pthread_rwlock_unlock(&lock_);
    return value;
  }
  int read_unlocked_bad() { return value_; }

 private:
  std::mutex writers_;
  pthread_rwlock_t lock_;
  int value_ = 0;
};

class TryAndTimedLocks {
 public:
  void write_ok(int v) {
    if (pthread_rwlock_trywrlock(&lock_) == 0) {
      value_ = v;
      pthread_rwlock_unlock(&lock_);
    }
  }
  void write_timed_ok(int v, const struct timespec* deadline) {
    if (pthread_rwlock_timedwrlock(&lock_, deadline) == 0) {
      value_ = v;
      pthread_rwlock_unlock(&lock_);
    }
  }
  int read_try_ok() {
    int value = -1;
    if (pthread_rwlock_tryrdlock(&lock_) == 0) {
      value = value_;
      pthread_rwlock_unlock(&lock_);
    }
    return value;
  }
  int read_timed_ok(const struct timespec* deadline) {
    int value = -1;
    if (pthread_rwlock_timedrdlock(&lock_, deadline) == 0) {
      value = value_;
      pthread_rwlock_unlock(&lock_);
    }
    return value;
  }
  int read_when_try_failed_bad() {
    if (pthread_rwlock_tryrdlock(&lock_) != 0) {
      return value_;
    }
    pthread_rwlock_unlock(&lock_);
    return -1;
  }

 private:
  pthread_rwlock_t lock_;
  int value_ = 0;
};

// A read lock does not exclude other readers, so a write under it races with
// them, but read and write locks are not told apart.
class WriteUnderReadLock {
 public:
  void write_under_read_lock(int v) {
    pthread_rwlock_rdlock(&lock_);
    value_ = v;
    pthread_rwlock_unlock(&lock_);
  }
  int FN_read_shared_bad() {
    pthread_rwlock_rdlock(&lock_);
    int value = value_;
    pthread_rwlock_unlock(&lock_);
    return value;
  }

 private:
  pthread_rwlock_t lock_;
  int value_ = 0;
};
} // namespace pthread_rwlock
