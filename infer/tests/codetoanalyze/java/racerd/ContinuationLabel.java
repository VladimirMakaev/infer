/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
package kotlin.coroutines.jvm.internal;

import java.util.concurrent.locks.ReentrantLock;
import javax.annotation.concurrent.ThreadSafe;

// Minimal declaration of the stdlib base class of the continuations kotlinc generates.
abstract class ContinuationImpl {}

// Only kotlinc's dispatch on a suspend method's own continuation resumes that method. Here the
// continuations are written by hand and handed to ordinary methods, so a test of their label is
// program logic: every path stays, and the races behind it must still be reported.
@ThreadSafe
class ContinuationLabel {
  static final class Handwritten extends ContinuationImpl {
    final int label;

    Handwritten(int label) {
      this.label = label;
    }
  }

  private final ReentrantLock mutex = new ReentrantLock();
  private int value;
  private int guarded;

  void writeLocked() {
    mutex.lock();
    try {
      value++;
    } finally {
      mutex.unlock();
    }
  }

  int compareLabelBad(Handwritten continuation) {
    if (continuation.label != 1) {
      return 0;
    }
    return value;
  }

  private static Handwritten supply() {
    return new Handwritten(1);
  }

  int switchOnSuppliedLabelBad() {
    switch (supply().label) {
      case 1:
        return value;
      case 2:
        return 2;
      default:
        return 0;
    }
  }

  // the lock taken by tryLock is still held after the paths join again
  void tryLockAcrossLabelTestOk(Handwritten continuation) {
    boolean held = mutex.tryLock();
    if (continuation.label != 1) {
      opaque();
    }
    if (held) {
      try {
        guarded++;
      } finally {
        mutex.unlock();
      }
    }
  }

  int readGuardedOk() {
    mutex.lock();
    try {
      return guarded;
    } finally {
      mutex.unlock();
    }
  }

  private static void opaque() {}

  // A continuation class named as kotlinc would name one for [twoReceiversBad], but the label that
  // selects the arm and the label that is stored belong to different objects.
  static final class twoReceiversBad$1 extends ContinuationImpl {
    int label;
  }

  int twoReceiversBad(
      twoReceiversBad$1 selected, twoReceiversBad$1 unrelated, kotlin.coroutines.Continuation<?> c) {
    switch (selected.label) {
      case 1:
        return value;
      case 0:
        unrelated.label = 1;
        return 0;
      default:
        return 2;
    }
  }
}

// A continuation whose invokeSuspend is written by hand: arm 1 is only reached by resuming it, so
// it is not redundant with anything, and its read races with the locked write.
@ThreadSafe
final class HandwrittenResumeBad extends ContinuationImpl {
  static final Object SUSPENDED = new Object();

  private final ReentrantLock mutex = new ReentrantLock();
  private int label;
  private int value;

  public Object invokeSuspend(Object result) {
    switch (this.label) {
      case 0:
        this.label = 1;
        return SUSPENDED;
      case 1:
        return value;
      default:
        throw new IllegalStateException();
    }
  }

  void writeLocked() {
    mutex.lock();
    try {
      value++;
    } finally {
      mutex.unlock();
    }
  }
}
