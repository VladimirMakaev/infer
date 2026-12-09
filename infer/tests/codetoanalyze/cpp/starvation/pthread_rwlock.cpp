/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <pthread.h>

namespace pthread_rwlock {

// Each thread holds one lock for reading and waits to take the other for
// writing, which the other thread's read lock blocks.
class ReadThenWrite {
 public:
  void read_first_then_write_second_bad() {
    pthread_rwlock_rdlock(&first_);
    pthread_rwlock_wrlock(&second_);
    pthread_rwlock_unlock(&second_);
    pthread_rwlock_unlock(&first_);
  }

  void read_second_then_write_first_bad() {
    pthread_rwlock_rdlock(&second_);
    pthread_rwlock_wrlock(&first_);
    pthread_rwlock_unlock(&first_);
    pthread_rwlock_unlock(&second_);
  }

 private:
  pthread_rwlock_t first_;
  pthread_rwlock_t second_;
};

// Read locks do not exclude each other, so taking two in opposite orders only
// deadlocks when writers wait on both and are preferred. A read lock is ordered
// like any other lock, as [lock_shared] is.
class ReadLocksInReverseOrder {
 public:
  void FP_read_first_then_read_second_ok() {
    pthread_rwlock_rdlock(&first_);
    pthread_rwlock_rdlock(&second_);
    pthread_rwlock_unlock(&second_);
    pthread_rwlock_unlock(&first_);
  }

  void FP_read_second_then_read_first_ok() {
    pthread_rwlock_rdlock(&second_);
    pthread_rwlock_rdlock(&first_);
    pthread_rwlock_unlock(&first_);
    pthread_rwlock_unlock(&second_);
  }

 private:
  pthread_rwlock_t first_;
  pthread_rwlock_t second_;
};

// A thread may take a read lock again. Each class has one lock, because self
// deadlocks are grouped per lock.
class ReadLockTwice {
 public:
  void read_lock_twice_ok() {
    pthread_rwlock_rdlock(&lock_);
    pthread_rwlock_rdlock(&lock_);
    pthread_rwlock_unlock(&lock_);
    pthread_rwlock_unlock(&lock_);
  }

 private:
  pthread_rwlock_t lock_;
};

// Read and write locks are not told apart, so taking the write lock twice is
// not reported either.
class WriteLockTwice {
 public:
  void FN_write_lock_twice_bad() {
    pthread_rwlock_wrlock(&lock_);
    pthread_rwlock_wrlock(&lock_);
    pthread_rwlock_unlock(&lock_);
    pthread_rwlock_unlock(&lock_);
  }

 private:
  pthread_rwlock_t lock_;
};
} // namespace pthread_rwlock
