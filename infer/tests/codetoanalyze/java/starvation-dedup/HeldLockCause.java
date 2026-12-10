/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

import android.os.IBinder;
import android.os.RemoteException;
import android.support.annotation.UiThread;
import java.util.concurrent.CountDownLatch;
import java.util.regex.Pattern;

class HeldLockCause {
  final Object mLock = new Object();
  final Object mRegexLock = new Object();
  final Object mPlainLock = new Object();
  final Object mOuter = new Object();
  final Object mInner = new Object();
  final Object mLatchLock = new Object();
  IBinder mBinder;
  Pattern mPattern;
  int mCount;

  // holds mLock across a regular expression compilation and, one call deeper, a binder
  // transaction that waits for its reply
  void compileThenTransact() throws RemoteException {
    synchronized (mLock) {
      mPattern = Pattern.compile("[a-z]+");
      transact();
    }
  }

  void transact() throws RemoteException {
    mBinder.transact(1, null, null, 0);
  }

  // one report, which names the transaction: it can keep the lock far longer than the
  // compilation, whose trace is shorter
  @UiThread
  void lockHeldAcrossTransactionBad() {
    synchronized (mLock) {
      mCount++;
    }
  }

  void compileOnly() {
    synchronized (mRegexLock) {
      mPattern = Pattern.compile("[0-9]+");
    }
  }

  // the compilation is still named when it is the only costly call under the lock
  @UiThread
  void lockHeldAcrossCompilationBad() {
    synchronized (mRegexLock) {
      mCount++;
    }
  }

  void countOnly() {
    synchronized (mPlainLock) {
      mCount++;
    }
  }

  @UiThread
  void lockHeldAcrossPlainCodeOk() {
    synchronized (mPlainLock) {
      mCount--;
    }
  }

  void matchUnderOuter(String regex, String input) {
    synchronized (mOuter) {
      Pattern.matches(regex, input);
    }
  }

  void transactUnderInner() throws RemoteException {
    synchronized (mInner) {
      transact();
    }
  }

  // Both acquisitions are reported at the outer one. The report stays on mOuter and the
  // match: the transaction is held under the other lock, mInner.
  @UiThread
  void lockOuterThenInnerBad() {
    synchronized (mOuter) {
      synchronized (mInner) {
        mCount++;
      }
    }
  }

  void matchThenAwait(String regex, String input) throws InterruptedException {
    synchronized (mLatchLock) {
      Pattern.matches(regex, input);
      awaitOpenLatch();
    }
  }

  void awaitOpenLatch() throws InterruptedException {
    new CountDownLatch(0).await();
  }

  // The latch is already open, so the await returns at once: the report keeps naming the match.
  @UiThread
  void lockHeldAcrossMatchAndOpenLatchBad() {
    synchronized (mLatchLock) {
      mCount++;
    }
  }
}
