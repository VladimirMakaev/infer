/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

import java.util.concurrent.Executor;

// Lock-order cycles of three monitors among work items: no two items take the same two monitors
// in reverse orders, yet three threads running them can each hold one and wait for the next.
class LockCycles {
  @ForUiThread private final Executor mUiThreadExecutor = null;
  @ForNonUiThread private final Executor mNonUiThreadExecutor = null;

  Object monitorA, monitorB, monitorC;

  // three background work items, so the cycle can close
  public void postCycleOnBackgroundThreadsBad() {
    mNonUiThreadExecutor.execute(
        new Runnable() {
          @Override
          public void run() {
            synchronized (monitorA) {
              synchronized (monitorB) {
              }
            }
          }
        });
    mNonUiThreadExecutor.execute(
        new Runnable() {
          @Override
          public void run() {
            synchronized (monitorB) {
              synchronized (monitorC) {
              }
            }
          }
        });
    mNonUiThreadExecutor.execute(
        new Runnable() {
          @Override
          public void run() {
            synchronized (monitorC) {
              synchronized (monitorA) {
              }
            }
          }
        });
  }

  Object monitorD, monitorE, monitorF;

  // two of the three work items run on the UI thread, one at a time, so the cycle cannot close
  public void postCycleTwoOnUiThreadOk() {
    mUiThreadExecutor.execute(
        new Runnable() {
          @Override
          public void run() {
            synchronized (monitorD) {
              synchronized (monitorE) {
              }
            }
          }
        });
    mUiThreadExecutor.execute(
        new Runnable() {
          @Override
          public void run() {
            synchronized (monitorE) {
              synchronized (monitorF) {
              }
            }
          }
        });
    mNonUiThreadExecutor.execute(
        new Runnable() {
          @Override
          public void run() {
            synchronized (monitorF) {
              synchronized (monitorD) {
              }
            }
          }
        });
  }

  java.util.concurrent.locks.ReentrantReadWriteLock.ReadLock readG, readH, readI;

  // three background readers: read locks are shared, so none of them waits for another
  public void postReadersCycleOnBackgroundThreadsOk() {
    mNonUiThreadExecutor.execute(
        new Runnable() {
          @Override
          public void run() {
            readG.lock();
            readH.lock();
            readH.unlock();
            readG.unlock();
          }
        });
    mNonUiThreadExecutor.execute(
        new Runnable() {
          @Override
          public void run() {
            readH.lock();
            readI.lock();
            readI.unlock();
            readH.unlock();
          }
        });
    mNonUiThreadExecutor.execute(
        new Runnable() {
          @Override
          public void run() {
            readI.lock();
            readG.lock();
            readG.unlock();
            readI.unlock();
          }
        });
  }

  Object monitorJ, monitorK, monitorL;

  // deadlocks are suppressed where this copy of the first step is posted, but not where the next
  // one is, which closes the cycle with the two other steps
  @android.annotation.SuppressLint("DEADLOCK")
  public void postFirstStepSuppressed() {
    mNonUiThreadExecutor.execute(
        new Runnable() {
          @Override
          public void run() {
            synchronized (monitorJ) {
              synchronized (monitorK) {
              }
            }
          }
        });
  }

  public void postFirstStepAgainBad() {
    mNonUiThreadExecutor.execute(
        new Runnable() {
          @Override
          public void run() {
            synchronized (monitorJ) {
              synchronized (monitorK) {
              }
            }
          }
        });
  }

  public void postOtherStepsBad() {
    mNonUiThreadExecutor.execute(
        new Runnable() {
          @Override
          public void run() {
            synchronized (monitorK) {
              synchronized (monitorL) {
              }
            }
          }
        });
    mNonUiThreadExecutor.execute(
        new Runnable() {
          @Override
          public void run() {
            synchronized (monitorL) {
              synchronized (monitorJ) {
              }
            }
          }
        });
  }

  Object monitorM, monitorN, monitorO;

  // the only copy of the first step is posted where deadlocks are suppressed, which suppresses the
  // cycle
  @android.annotation.SuppressLint("DEADLOCK")
  public void postOnlyFirstStepSuppressed() {
    mNonUiThreadExecutor.execute(
        new Runnable() {
          @Override
          public void run() {
            synchronized (monitorM) {
              synchronized (monitorN) {
              }
            }
          }
        });
  }

  public void postOtherStepsOfSuppressedCycleOk() {
    mNonUiThreadExecutor.execute(
        new Runnable() {
          @Override
          public void run() {
            synchronized (monitorN) {
              synchronized (monitorO) {
              }
            }
          }
        });
    mNonUiThreadExecutor.execute(
        new Runnable() {
          @Override
          public void run() {
            synchronized (monitorO) {
              synchronized (monitorM) {
              }
            }
          }
        });
  }

  Object monitorS, monitorT, monitorU;

  // this reverse of the first step of the cycle below is posted where deadlocks are suppressed, so
  // its inversion with that step covers nothing, and the cycle is reported
  @android.annotation.SuppressLint("DEADLOCK")
  public void postReverseOfFirstStepSuppressed() {
    mNonUiThreadExecutor.execute(
        new Runnable() {
          @Override
          public void run() {
            synchronized (monitorT) {
              synchronized (monitorS) {
              }
            }
          }
        });
  }

  public void postCycleBesideSuppressedReverseBad() {
    mNonUiThreadExecutor.execute(
        new Runnable() {
          @Override
          public void run() {
            synchronized (monitorS) {
              synchronized (monitorT) {
              }
            }
          }
        });
    mNonUiThreadExecutor.execute(
        new Runnable() {
          @Override
          public void run() {
            synchronized (monitorT) {
              synchronized (monitorU) {
              }
            }
          }
        });
    mNonUiThreadExecutor.execute(
        new Runnable() {
          @Override
          public void run() {
            synchronized (monitorU) {
              synchronized (monitorS) {
              }
            }
          }
        });
  }
}
