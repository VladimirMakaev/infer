/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
package kotlinx.coroutines.sync

import java.util.concurrent.CancellationException
import javax.annotation.concurrent.ThreadSafe
import kotlin.coroutines.resume
import kotlin.coroutines.suspendCoroutine

// The coroutine mutex of CoroutineMutex.kt, across suspensions that really suspend. An access the
// resumption makes look unprotected counts as protected only if every other access of its field
// holds the same mutex, and only if no other code can release that mutex while it is held across a
// suspension: the class must create it with `Mutex()` and use it only through its own lock calls.
// Otherwise the report stays.

interface Delays {
  suspend fun pause(ms: Long)
}

interface Items {
  suspend fun completed(): List<String>

  suspend fun failed(): List<String>

  suspend fun check(item: String): Boolean
}

// A script loop that polls with a real suspension and registers a callback under the lock. The
// class creates its mutex and only ever takes it by withLock, and every access of the callbacks
// holds it.
class ScriptLoop(private val delays: Delays) {
  private val mutex = Mutex()
  private val waiting = mutableListOf<() -> Unit>()
  private var notifications = 0

  suspend fun notifyWaitingOk() {
    mutex.withLock {
      notifications++
      waiting.forEach { it() }
      waiting.clear()
    }
  }

  suspend fun processLinesOk(lines: List<String>) {
    for (line in lines) {
      if (line.isEmpty()) {
        delays.pause(10)
        continue
      }
      var notified = false
      val callback = { notified = true }
      mutex.withLock { waiting.add(callback) }
      while (!notified) {
        delays.pause(10)
      }
      mutex.withLock { waiting.remove(callback) }
    }
  }

  // outside the lock
  fun resetNotificationsBad() {
    notifications = 0
  }
}

// A reconcile pass: real suspensions, then each item through a private suspending callee, all in
// the lock the class creates.
class Reconciler(private val items: Items) {
  private val mutex = Mutex()
  private val nextCheck = mutableMapOf<String, Long>()
  private val renewedAt = mutableMapOf<String, Long>()
  private var lastPass = 0L
  private var lastBatch = 0

  suspend fun reconcileOk(maxBatch: Int): Long =
      mutex.withLock {
        lastBatch = maxBatch
        val pass = ++lastPass
        val all = items.completed() + items.failed()
        val ids = all.toSet()
        nextCheck.keys.retainAll(ids)
        renewedAt.keys.retainAll(ids)
        val batch = all.filter { (nextCheck[it] ?: Long.MIN_VALUE) <= pass }.take(maxBatch)
        batch.forEach { reconcileItem(it) }
        pass
      }

  private suspend fun reconcileItem(item: String) {
    val renewed =
        try {
          items.check(item)
        } catch (error: CancellationException) {
          throw error
        } catch (error: Exception) {
          false
        }
    if (renewed) {
      renewedAt[item] = lastPass
    }
    nextCheck[item] = lastPass + 1
  }

  // outside the lock
  fun resetBatchBad() {
    lastBatch = 0
  }
}

// A field written in a loop that really suspends, and read, both under the same mutex, which the
// class creates.
@ThreadSafe
class GenuineLoop(private val delays: Delays) {
  private val mutex = Mutex()
  private var total = 0
  private var last = 0

  suspend fun addLinesOk(lines: List<String>) {
    mutex.withLock {
      for (line in lines) {
        delays.pause(10)
        if (line.isEmpty()) continue
        total += line.length
      }
    }
  }

  suspend fun readTotalOk(): Int = mutex.withLock { total }

  // after the locked loop, outside the lock
  suspend fun recordAfterLoopBad(lines: List<String>) {
    mutex.withLock {
      for (line in lines) {
        delays.pause(10)
        if (line.isEmpty()) continue
      }
    }
    delays.pause(10)
    last = lines.size
  }
}

// Two different mutexes do not protect a field from each other, also across a resumption.
@ThreadSafe
class DistinctMutexes(private val writeMutex: Mutex, private val readMutex: Mutex) {
  private var value = 0
  private var ownedValue = 0
  private val writerOwner = Any()
  private val readerOwner = Any()

  private suspend fun hop(x: String): String = x

  suspend fun writeUnderWriteMutex(xs: List<String>) {
    writeMutex.withLock {
      for (x in xs) {
        hop(x)
        if (x.isEmpty()) continue
        value++
      }
    }
  }

  suspend fun readUnderOtherMutexBad(): Int = readMutex.withLock { value }

  suspend fun writeUnderWriteMutexWithOwner(xs: List<String>) {
    writeMutex.withLock(writerOwner) {
      for (x in xs) {
        hop(x)
        if (x.isEmpty()) continue
        ownedValue++
      }
    }
  }

  suspend fun readUnderOtherMutexWithOwnerBad(): Int = readMutex.withLock(readerOwner) { ownedValue }
}

// The same with a conditional acquisition.
@ThreadSafe
class DistinctTryLock(private val writeMutex: Mutex, private val readMutex: Mutex) {
  private var value = 0

  private suspend fun hop(x: String): String = x

  suspend fun writeWithTryLock(x: String) {
    val held = writeMutex.tryLock()
    hop(x)
    if (held) {
      try {
        value++
      } finally {
        writeMutex.unlock()
      }
    }
  }

  suspend fun readUnderOtherMutexBad(): Int = readMutex.withLock { value }
}

// The same shapes under one mutex are protected.
@ThreadSafe
class SameMutex(private val mutex: Mutex) {
  private var value = 0
  private var tried = 0

  private suspend fun hop(x: String): String = x

  suspend fun writeInLoopOk(xs: List<String>) {
    mutex.withLock {
      for (x in xs) {
        hop(x)
        if (x.isEmpty()) continue
        value++
      }
    }
  }

  suspend fun readOk(): Int = mutex.withLock { value }

  suspend fun writeWithTryLockOk(x: String) {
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

  suspend fun readTriedOk(): Int = mutex.withLock { tried }
}

// A mutex released by other code during the suspension is not held after it: a callback unlocks
// it before resuming the caller.
@ThreadSafe
class ReleasedWhileSuspended(private val mutex: Mutex, private val delays: Delays) {
  private var count = 0

  suspend fun releaseFromCallback() {
    delays.pause(1)
    mutex.unlock()
  }

  suspend fun writeAfterReleaseBad(xs: List<String>) {
    mutex.withLock {
      for (x in xs) {
        releaseFromCallback()
        delays.pause(1)
        if (x.isEmpty()) continue
        count++
      }
      mutex.lock()
    }
  }

  // races with the write after the release
  suspend fun readCountBad(): Int = mutex.withLock { count }
}

// A mutex field that other code reassigns: after a suspension the field may hold another mutex,
// which a second caller takes while the first still writes.
@ThreadSafe
class ReassignedMutex(private var mutex: Mutex, private val delays: Delays) {
  private var total = 0

  fun replaceBad(other: Mutex) {
    mutex = other
  }

  suspend fun addInLoopBad(xs: List<String>) {
    mutex.withLock {
      for (x in xs) {
        delays.pause(1)
        if (x.isEmpty()) continue
        total += x.length
      }
    }
  }

  suspend fun readTotalBad(): Int = mutex.withLock { total }
}

// A lock acquisition cancelled before it succeeds holds nothing, so the handler's write races with
// the locked read. The analysis does not follow exceptional edges, so it is missed.
@ThreadSafe
class CancelledAcquisition(private val mutex: Mutex, private val delays: Delays) {
  private var cancelled = 0

  suspend fun FN_writeAfterCancelledLockBad(xs: List<String>) {
    try {
      mutex.withLock {
        for (x in xs) {
          delays.pause(1)
        }
      }
    } catch (error: CancellationException) {
      cancelled++
      throw error
    }
  }

  suspend fun readCancelledOk(): Int = mutex.withLock { cancelled }
}

// The same mutex, but the field is also written without it: the increment in the loop races with
// that write, and the loop keeps its report, as nothing protects the field from every access.
@ThreadSafe
class SameMutexUnlockedPartner {
  private val mutex = Mutex()
  private var value = 0

  private suspend fun hop(x: String): String = x

  suspend fun writeAgainstUnlockedPartnerBad(xs: List<String>) {
    mutex.withLock {
      for (x in xs) {
        hop(x)
        if (x.isEmpty()) continue
        value++
      }
    }
  }

  fun unlockedWriteBad() {
    value = 0
  }
}

// A reader that does not suspend takes a different mutex with tryLock: no protection.
@ThreadSafe
class MixedMutexes {
  private val a = Mutex()
  private val b = Mutex()
  private var value = 0

  private suspend fun hop(s: String): String = s

  suspend fun writeInLoopBad(xs: List<String>) {
    a.withLock {
      for (x in xs) {
        hop(x)
        if (x.isEmpty()) continue
        value++
      }
    }
  }

  fun readUnderOtherTryLockBad(): Int {
    if (!b.tryLock()) return -1
    try {
      return value
    } finally {
      b.unlock()
    }
  }
}

// The same reader under the writer's mutex is protected.
@ThreadSafe
class SameMutexTryLockReader {
  private val a = Mutex()
  private var value = 0

  private suspend fun hop(s: String): String = s

  suspend fun writeInLoopOk(xs: List<String>) {
    a.withLock {
      for (x in xs) {
        hop(x)
        if (x.isEmpty()) continue
        value++
      }
    }
  }

  fun readUnderSameTryLockOk(): Int {
    if (!a.tryLock()) return -1
    try {
      return value
    } finally {
      a.unlock()
    }
  }
}

// Either mutex may be held in the loop, so the reader under one of them races with the writer
// that took the other.
@ThreadSafe
class JoinedMutexes {
  private val a = Mutex()
  private val b = Mutex()
  private var value = 0

  private suspend fun hop(s: String): String = s

  suspend fun writeEitherBad(useA: Boolean, xs: List<String>) {
    if (useA) a.lock() else b.lock()
    try {
      for (x in xs) {
        hop(x)
        if (x.isEmpty()) continue
        value++
      }
    } finally {
      if (useA) a.unlock() else b.unlock()
    }
  }

  suspend fun readUnderOneBad(): Int = a.withLock { value }
}

// The same with tryLock.
@ThreadSafe
class JoinedTryMutexes {
  private val a = Mutex()
  private val b = Mutex()
  private var value = 0

  private suspend fun hop(s: String): String = s

  suspend fun writeEitherBad(useA: Boolean, xs: List<String>) {
    if (useA) {
      if (!a.tryLock()) return
    } else {
      if (!b.tryLock()) return
    }
    try {
      for (x in xs) {
        hop(x)
        if (x.isEmpty()) continue
        value = x.length
      }
    } finally {
      if (useA) a.unlock() else b.unlock()
    }
  }

  suspend fun readUnderOneBad(): Int = a.withLock { value }
}

// Two writers under different mutexes and no reader: the loop write keeps its report. RacerD does
// not tell locks apart outside a resumption, so the other write is not reported.
@ThreadSafe
class WritesOnly {
  private val a = Mutex()
  private val b = Mutex()
  private var value = 0

  private suspend fun hop(s: String): String = s

  suspend fun writeInLoopBad(xs: List<String>) {
    a.withLock {
      for (x in xs) {
        hop(x)
        if (x.isEmpty()) continue
        value = x.length
      }
    }
  }

  suspend fun FN_writeUnderOtherMutexBad(v: Int) {
    b.withLock { value = v }
  }
}

// One mutex under two fields: with no resumption in between there is nothing to decide.
@ThreadSafe
class AliasedFields {
  private val a = Mutex()
  private val b = a
  private var value = 0

  suspend fun writeOk(v: Int) {
    a.withLock { value = v }
  }

  suspend fun readOk(): Int = b.withLock { value }
}

// The same mutex across a resumption: the two fields are not known to hold one mutex, so the
// report stays.
@ThreadSafe
class AliasedFieldsInLoop {
  private val a = Mutex()
  private val b = a
  private var value = 0

  private suspend fun hop(s: String): String = s

  suspend fun FP_writeInLoopOk(xs: List<String>) {
    a.withLock {
      for (x in xs) {
        hop(x)
        if (x.isEmpty()) continue
        value++
      }
    }
  }

  suspend fun FP_readThroughOtherFieldOk(): Int = b.withLock { value }
}

interface Waiter {
  suspend fun waitForPeer()
}

class UnlockingWaiter(private val original: Mutex) : Waiter {
  override suspend fun waitForPeer() {
    suspendCoroutine<Unit> { c ->
      Thread {
            original.unlock()
            c.resume(Unit)
          }
          .start()
    }
  }
}

// A mutex the caller supplies may be released by other code during the suspension, as here by a
// waiter holding the same mutex: the write after it races with the locked read.
@ThreadSafe
class ConstructorAlias(private val mutex: Mutex, private val waiter: Waiter) {
  private var value = 0

  suspend fun writeAfterWaitBad(xs: List<String>) {
    mutex.withLock {
      for (x in xs) {
        waiter.waitForPeer()
        if (x.isEmpty()) continue
        value++
      }
    }
  }

  suspend fun readBad(): Int = mutex.withLock { value }
}

fun aliasesOfSameMutex(): ConstructorAlias {
  val m = Mutex()
  return ConstructorAlias(m, UnlockingWaiter(m))
}

interface Pause {
  suspend fun pause(ms: Long)
}

class ExternalUnlock(private val original: Mutex) : Pause {
  override suspend fun pause(ms: Long) {
    original.unlock()
  }
}

// The same with the mutex locked in the loop and released by the pause. Missed: the write follows a
// lock, and nothing says that the pause releases it.
@ThreadSafe
class BorrowedMutex(private val mutex: Mutex, private val pause: Pause) {
  private var value = 0

  suspend fun FN_writeAfterPauseBad(xs: List<String>) {
    for (x in xs) {
      mutex.lock()
      pause.pause(1)
      if (x.isNotEmpty()) value++
      mutex.lock()
      mutex.unlock()
    }
  }

  suspend fun FN_readBad(): Int = mutex.withLock { value }
}
