/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.checkers;

// test that we can infer when code needs to be thread-safe even without annotations
public class Inference {

  int mField1;

  synchronized void writeUnderLock1Ok() {
    mField1 = 1;
  }

  // should report because there's a write in a method that we think can run on multiple threads
  int unprotectedRead1Bad() {
    int ret = mField1;
    return ret;
  }

  int mField2;

  void writeUnderLock2Ok() {
    synchronized (this) {
      mField2 = 2;
    }
  }

  int unprotectedRead2Bad() {
    int ret = mField2;
    return ret;
  }

  // Known limitation: transitive Java lock use does not establish caller concurrency.
  // The scoped-guard rule does not provide thread evidence through this helper.
  int mField3;

  // empty call that uses a lock
  private synchronized void useLock() {}

  int FN_useLockInCalleeThenReadBad() {
    useLock();
    return mField3;
  }

  void FN_writeToFieldWrittenInLockUsingMethodBad() {
    mField3 = 3;
  }

  int mField4;
  int mField5;

  synchronized int readInsideSyncCoincidentally() {
    mField4 = 4; // we will assume this needs to be protected...
    int ret = mField5; // ...but not this
    return ret;
  }

  int read4OutsideSyncBad() {
    int ret = mField4; // report
    return ret;
  }

  void write5OutsideSyncOk() {
    mField5 = 5; // don't report
  }

  // Known limitation: a helper that returns holding a lock does not establish its caller's
  // concurrency in Java; a callee's single lock operation is passed to callers in C and C++ only.
  int mField6;

  private static void acquireHelperLock(java.util.concurrent.locks.ReentrantLock lock) {
    lock.lock();
  }

  private static void releaseHelperLock(java.util.concurrent.locks.ReentrantLock lock) {
    lock.unlock();
  }

  void writeUnderHelperLock(java.util.concurrent.locks.ReentrantLock lock) {
    acquireHelperLock(lock);
    mField6 = 6;
    releaseHelperLock(lock);
  }

  int FN_readAfterHelperLockWriteBad() {
    return mField6;
  }
}
