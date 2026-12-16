/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.checkers;

import com.facebook.infer.annotation.ThreadSafe;
import java.util.concurrent.atomic.AtomicReference;
import java.util.concurrent.atomic.AtomicReferenceFieldUpdater;

// Once-only initialisation. Double-checked locking on a plain field is a real race: the first
// read takes no lock and can see the reference before the object it points to. It is reported;
// a volatile field or an atomic is not. When every reader takes the monitor before its read
// (lock-then-read), the initialising unlock happens-before the read and there is no race, but
// RacerD pairs a read after the monitor exit with the locked write without that ordering, so
// those shapes are reported too (FP_, like FP_lazyInitOk in ThreadSafeExample.java).
@ThreadSafe
public class OnceInit {
  static class Res {}

  private static final Object sLock = new Object();

  private static Res sLockedPlain;

  // FP: every caller locks sLock before the read, so the only write happens-before it
  public static Res FP_lockThenReadPlainOk() {
    synchronized (sLock) {
      if (sLockedPlain == null) {
        sLockedPlain = new Res();
      }
    }
    return sLockedPlain;
  }

  private static Res sDclPlain;

  public static Res doubleCheckedPlainBad() {
    if (sDclPlain == null) {
      synchronized (sLock) {
        if (sDclPlain == null) {
          sDclPlain = new Res();
        }
      }
    }
    return sDclPlain;
  }

  private Res mDclPlain;

  public Res doubleCheckedInstancePlainBad() {
    if (mDclPlain == null) {
      synchronized (this) {
        if (mDclPlain == null) {
          mDclPlain = new Res();
        }
      }
    }
    return mDclPlain;
  }

  // the field holding the atomic is itself plain and written lazily
  private static AtomicReference<Res> sLazyRef;

  // FP: lock-then-read again, so the holder is safely published to every caller
  public static Res FP_lockThenReadAtomicHolderOk() {
    synchronized (sLock) {
      if (sLazyRef == null) {
        sLazyRef = new AtomicReference<>(new Res());
      }
    }
    return sLazyRef.get();
  }

  private static volatile Res sLockedVolatile;

  public static Res lockThenReadVolatileOk() {
    synchronized (sLock) {
      if (sLockedVolatile == null) {
        sLockedVolatile = new Res();
      }
    }
    return sLockedVolatile;
  }

  private static volatile Res sDclVolatile;

  public static Res doubleCheckedVolatileOk() {
    if (sDclVolatile == null) {
      synchronized (sLock) {
        if (sDclVolatile == null) {
          sDclVolatile = new Res();
        }
      }
    }
    return sDclVolatile;
  }

  private static volatile Res sDclVolatileLocal;

  public static Res doubleCheckedVolatileThroughLocalOk() {
    Res res = sDclVolatileLocal;
    if (res == null) {
      synchronized (sLock) {
        res = sDclVolatileLocal;
        if (res == null) {
          res = new Res();
          sDclVolatileLocal = res;
        }
      }
    }
    return res;
  }

  private volatile Res mDclVolatile;

  public Res doubleCheckedInstanceVolatileOk() {
    if (mDclVolatile == null) {
      synchronized (this) {
        if (mDclVolatile == null) {
          mDclVolatile = new Res();
        }
      }
    }
    return mDclVolatile;
  }

  private static final AtomicReference<Res> sCasRef = new AtomicReference<>();

  public static Res compareAndSetAtomicOk() {
    Res res = sCasRef.get();
    if (res == null) {
      sCasRef.compareAndSet(null, new Res());
      res = sCasRef.get();
    }
    return res;
  }

  private static final AtomicReference<Res> sLockedRef = new AtomicReference<>();

  public static Res lockThenSetAtomicOk() {
    synchronized (sLock) {
      if (sLockedRef.get() == null) {
        sLockedRef.set(new Res());
      }
    }
    return sLockedRef.get();
  }

  private volatile Res mUpdated;

  private static final AtomicReferenceFieldUpdater<OnceInit, Res> sUpdater =
      AtomicReferenceFieldUpdater.newUpdater(OnceInit.class, Res.class, "mUpdated");

  public Res fieldUpdaterOk() {
    Res res = mUpdated;
    if (res == null) {
      sUpdater.compareAndSet(this, null, new Res());
      res = mUpdated;
    }
    return res;
  }
}
