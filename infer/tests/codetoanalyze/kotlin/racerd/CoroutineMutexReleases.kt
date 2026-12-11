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

// The mutexes of CoroutineMutexIdentity.kt, released by code other than their holder while the
// holder is suspended: the access after the resumption then races with the locked one, so the
// resumption is kept.

// A class-created mutex in a field that code outside the class can read (`@JvmField`).
@ThreadSafe
class ExposedMutex(private val delays: Delays) {
  @JvmField val mutex = Mutex()
  private var value = 0

  suspend fun writeAfterPauseBad(lines: List<String>) {
    mutex.withLock {
      for (line in lines) {
        delays.pause(10)
        if (line.isEmpty()) continue
        value += line.length
      }
      if (!mutex.isLocked) mutex.lock()
    }
  }

  suspend fun readBad(): Int = mutex.withLock { value }
}

fun releaseFromOutside(target: ExposedMutex) = target.mutex.unlock()

// The same, released by a method of another class.
@ThreadSafe
class ExposedMutexOtherClass(private val delays: Delays) {
  @JvmField val mutex = Mutex()
  private var total = 0

  suspend fun addInLoopBad(xs: List<String>) {
    mutex.withLock {
      for (x in xs) {
        delays.pause(1)
        if (x.isEmpty()) continue
        total += x.length
      }
    }
  }

  suspend fun readBad(): Int = mutex.withLock { total }
}

class OutsideReleaser(private val holder: ExposedMutexOtherClass) {
  fun release() {
    holder.mutex.unlock()
  }
}

// A method of the class unlocks the mutex where it does not hold it.
@ThreadSafe
class DirectUnheldUnlock(private val delays: Delays) {
  private val a = Mutex()
  private var value = 0

  fun release(takeFirst: Boolean) {
    if (takeFirst && a.tryLock()) {
      a.unlock()
      return
    }
    a.unlock()
  }

  suspend fun writeAfterPauseBad(lines: List<String>) {
    a.withLock {
      for (line in lines) {
        delays.pause(10)
        if (line.isEmpty()) continue
        value += line.length
      }
    }
  }

  suspend fun readBad(): Int = a.withLock { value }
}

// The same through a local that holds either of two mutexes.
@ThreadSafe
class JoinedUnheldUnlock(private val delays: Delays) {
  private val a = Mutex()
  private val b = Mutex()
  private var value = 0

  fun release(first: Boolean, takeFirst: Boolean) {
    if (takeFirst && a.tryLock()) {
      a.unlock()
      return
    }
    val chosen = if (first) a else b
    chosen.unlock()
  }

  suspend fun writeAfterPauseBad(lines: List<String>) {
    a.withLock {
      for (line in lines) {
        delays.pause(10)
        if (line.isEmpty()) continue
        value += line.length
      }
    }
  }

  suspend fun readBad(): Int = a.withLock { value }
}

// The same two releases, from a callback that resumes the holder.
@ThreadSafe
class DirectCallbackUnlock {
  private val a = Mutex()
  private var value = 0

  private fun release(takeFirst: Boolean) {
    if (takeFirst && a.tryLock()) {
      a.unlock()
      return
    }
    a.unlock()
  }

  private suspend fun pauseAndRelease() {
    suspendCoroutineUninterceptedOrReturn<Unit> { k ->
      Thread {
            release(takeFirst = false)
            k.resume(Unit)
          }
          .start()
      COROUTINE_SUSPENDED
    }
  }

  suspend fun writeAfterPauseBad(lines: List<String>) {
    a.withLock {
      for (line in lines) {
        pauseAndRelease()
        if (line.isEmpty()) continue
        value++
      }
      a.lock()
    }
  }

  suspend fun readBad(): Int = a.withLock { value }
}

@ThreadSafe
class JoinedCallbackUnlock {
  private val a = Mutex()
  private val b = Mutex()
  private var value = 0

  private fun release(first: Boolean, takeFirst: Boolean) {
    if (takeFirst && a.tryLock()) {
      a.unlock()
      return
    }
    val chosen = if (first) a else b
    chosen.unlock()
  }

  private suspend fun pauseAndRelease() {
    suspendCoroutineUninterceptedOrReturn<Unit> { k ->
      Thread {
            release(first = true, takeFirst = false)
            k.resume(Unit)
          }
          .start()
      COROUTINE_SUSPENDED
    }
  }

  suspend fun writeAfterPauseBad(lines: List<String>) {
    a.withLock {
      for (line in lines) {
        pauseAndRelease()
        if (line.isEmpty()) continue
        value++
      }
      a.lock()
    }
  }

  suspend fun readBad(): Int = a.withLock { value }
}

// Nobody else can release the private mutex the class creates: protected.
@ThreadSafe
class PrivateMutexControl(private val delays: Delays) {
  private val a = Mutex()
  private var value = 0

  suspend fun writeAfterPauseOk(lines: List<String>) {
    a.withLock {
      for (line in lines) {
        delays.pause(10)
        if (line.isEmpty()) continue
        value += line.length
      }
    }
  }

  suspend fun readOk(): Int = a.withLock { value }
}
