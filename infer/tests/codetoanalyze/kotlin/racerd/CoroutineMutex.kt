/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
package kotlinx.coroutines.sync

import javax.annotation.concurrent.ThreadSafe
import kotlin.coroutines.intrinsics.COROUTINE_SUSPENDED
import kotlin.coroutines.intrinsics.suspendCoroutineUninterceptedOrReturn
import kotlin.coroutines.resume

// Minimal declarations of the coroutine mutex, so the real `withLock { }` can be compiled here
// without depending on kotlinx-coroutines. The Java counterpart of this test pins the lowering
// these produce; this one pins that kotlinc really does produce it.
interface Mutex {
  val isLocked: Boolean

  suspend fun lock(owner: Any? = null)

  fun tryLock(owner: Any? = null): Boolean

  fun unlock(owner: Any? = null)
}

suspend inline fun <T> Mutex.withLock(owner: Any? = null, action: () -> T): T {
  lock(owner)
  try {
    return action()
  } finally {
    unlock(owner)
  }
}

@ThreadSafe
class CoroutineMutex(private val mutex: Mutex) {

  private var reason: String? = null
  private var counted = 0
  private var unguarded = 0

  private suspend fun hop(x: String): String = x

  suspend fun withLockWriteOk(r: String) {
    mutex.withLock { reason = r }
  }

  suspend fun withLockReadOk(): String? = mutex.withLock { reason }

  // `withLock` is inline, so a suspension INSIDE the guarded body is legal: the lock is taken
  // under one resumption label of the generated state machine and the access runs under a later
  // one. This is the shape the field report came from, and the reason the test is here and not
  // only in Java.
  suspend fun withLockSuspendingBodyOk(r: String) {
    mutex.withLock { reason = hop(r) }
  }

  private var looped = 0
  private var recorded = 0
  private var released = 0

  private suspend fun record(x: String) {
    hop(x)
    recorded++
  }

  // A suspension inside a loop resumes inside the loop body, so the state machine enters the loop
  // at two places; the lock taken before the loop is still held after resuming at either.
  suspend fun withLockLoopSuspendingBodyOk(xs: List<String>) {
    mutex.withLock {
      for (x in xs) {
        hop(x)
        if (x.isEmpty()) continue
        looped++
      }
    }
  }

  // the same through a private suspending callee that is only called under the lock
  suspend fun withLockLoopSuspendingCalleeOk(xs: List<String>) {
    mutex.withLock {
      for (x in xs) {
        hop(x)
        if (x.isEmpty()) continue
        record(x)
      }
    }
  }

  suspend fun withLockReadRecordedOk(): Int = mutex.withLock { recorded }

  // released before the suspension, so not held after resuming
  suspend fun loopWriteAfterUnlockBad(xs: List<String>) {
    for (x in xs) {
      mutex.withLock { hop(x) }
      hop(x)
      if (x.isEmpty()) continue
      released++
    }
  }

  private var tried = 0

  // the lock taken by tryLock is still held after resuming from the suspension point
  suspend fun tryLockAcrossSuspensionOk(x: String) {
    val held = mutex.tryLock()
    hop(x)
    if (held) {
      try {
        tried++
      } finally {
        mutex.unlock()
      }
    }
  }

  suspend fun withLockReadTriedOk(): Int = mutex.withLock { tried }

  suspend fun tryLockTakenOk() {
    if (mutex.tryLock()) {
      try {
        counted++
      } finally {
        mutex.unlock()
      }
    }
  }

  suspend fun tryLockReadOk(): Int = mutex.withLock { counted }

  // The model must still report what the mutex does not guard.
  fun unguardedWriteBad(n: Int) {
    unguarded = n
  }

  fun unguardedReadBad(): Int = unguarded
}

// A genuine suspension: the callback releases the mutex before it resumes the caller, so the write
// after it is not protected, although the class creates the mutex and keeps it to itself. A class
// with code that releases a mutex it does not hold gets no credit for that mutex across a
// resumption anywhere, so this is kept apart from the shapes above.
@ThreadSafe
class CallbackReleasedMutex {
  private val mutex = Mutex()
  private var afterCallbackUnlock = 0

  private suspend fun unlockAndResume() {
    suspendCoroutineUninterceptedOrReturn<Unit> { continuation ->
      Thread {
            mutex.unlock()
            continuation.resume(Unit)
          }
          .start()
      COROUTINE_SUSPENDED
    }
  }

  suspend fun loopWriteAfterCallbackUnlockBad(xs: List<String>) {
    mutex.withLock {
      for (x in xs) {
        unlockAndResume()
        if (x.isEmpty()) continue
        afterCallbackUnlock++
      }
      mutex.lock()
    }
  }
}
