/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
package kotlinx.coroutines.sync

import javax.annotation.concurrent.ThreadSafe

// The mutexes of CoroutineMutexIdentity.kt, each created by its class and only ever locked by it,
// with accesses that the mutex does not protect: the resumption is kept.

// One helper called under the mutex in the loop and again after the mutex is released.
@ThreadSafe
class LockedAndUnlockedCalls(private val delays: Delays) {
  private val a = Mutex()
  private var value = 0

  private fun increment(line: String) {
    value += line.length
  }

  suspend fun writeBad(lines: List<String>) {
    a.withLock {
      for (line in lines) {
        delays.pause(10)
        if (line.isEmpty()) continue
        increment(line)
      }
    }
    increment("unlocked")
  }

  suspend fun readBad(): Int = a.withLock { value }
}

object SharedState {
  @JvmField var value = 0
}

// Each object has its own mutex, and all of them write one static field.
@ThreadSafe
class PerInstanceLockForStatic(private val delays: Delays) {
  private val a = Mutex()

  suspend fun writeBad(lines: List<String>) {
    a.withLock {
      for (line in lines) {
        delays.pause(10)
        if (line.isEmpty()) continue
        SharedState.value += line.length
      }
    }
  }

  suspend fun readBad(): Int = a.withLock { SharedState.value }
}

class SharedCell(@JvmField var value: Int)

// The same with a cell that objects may share.
@ThreadSafe
class PerInstanceLockForSharedCell(private val cell: SharedCell, private val delays: Delays) {
  private val a = Mutex()

  suspend fun writeBad(lines: List<String>) {
    a.withLock {
      for (line in lines) {
        delays.pause(10)
        if (line.isEmpty()) continue
        cell.value += line.length
      }
    }
  }

  suspend fun readBad(): Int = a.withLock { cell.value }
}

// The loop writes another object's field under this object's mutex, while that object reads it
// under its own. RacerD takes an access through a parameter as the caller's, and keys it apart
// from the field of the receiver, so it reports neither, with or without the suspension.
@ThreadSafe
class OtherInstanceField(private val delays: Delays) {
  private val mutex = Mutex()
  private var balance = 0

  suspend fun FN_depositAllIntoBad(other: OtherInstanceField, lines: List<String>) {
    mutex.withLock {
      for (line in lines) {
        delays.pause(10)
        if (line.isEmpty()) continue
        other.balance += line.length
      }
    }
  }

  suspend fun FN_readBalanceBad(): Int = mutex.withLock { balance }
}

// The same with the other object in a field: the write is reported, the read is keyed apart.
@ThreadSafe
class PeerField(private val peer: PeerField, private val delays: Delays) {
  private val mutex = Mutex()
  private var balance = 0

  suspend fun depositAllIntoPeerBad(lines: List<String>) {
    mutex.withLock {
      for (line in lines) {
        delays.pause(10)
        if (line.isEmpty()) continue
        peer.balance += line.length
      }
    }
  }

  suspend fun FN_readBalanceBad(): Int = mutex.withLock { balance }
}

// The loop writes its own field, and another method writes that field of another object under
// its own mutex, which is reported as the loop's race (the write through the parameter is not).
@ThreadSafe
class OtherInstanceWriter(private val delays: Delays) {
  private val mutex = Mutex()
  private var balance = 0

  suspend fun addAllBad(lines: List<String>) {
    mutex.withLock {
      for (line in lines) {
        delays.pause(10)
        if (line.isEmpty()) continue
        balance += line.length
      }
    }
  }

  suspend fun FN_resetOtherBad(other: OtherInstanceWriter) {
    mutex.withLock { other.balance = 0 }
  }
}

// A collection the class creates and keeps to itself, as a field of each object: protected.
@ThreadSafe
class OwnCollection(private val delays: Delays) {
  private val mutex = Mutex()
  private val items = mutableListOf<String>()

  suspend fun addAllOk(lines: List<String>) {
    mutex.withLock {
      for (line in lines) {
        delays.pause(10)
        if (line.isEmpty()) continue
        items.add(line)
      }
    }
  }

  suspend fun countOk(): Int = mutex.withLock { items.size }
}

// A collection the constructor is given, which objects may share.
@ThreadSafe
class GivenCollection(private val items: MutableList<String>, private val delays: Delays) {
  private val mutex = Mutex()

  suspend fun addAllBad(lines: List<String>) {
    mutex.withLock {
      for (line in lines) {
        delays.pause(10)
        if (line.isEmpty()) continue
        items.add(line)
      }
    }
  }

  suspend fun countBad(): Int = mutex.withLock { items.size }
}

// A field the class makes public, which code of other classes may write under other mutexes.
@ThreadSafe
class PublicField(private val delays: Delays) {
  private val mutex = Mutex()
  @JvmField var total = 0

  suspend fun addLinesBad(lines: List<String>) {
    mutex.withLock {
      for (line in lines) {
        delays.pause(10)
        if (line.isEmpty()) continue
        total += line.length
      }
    }
  }

  suspend fun readTotalBad(): Int = mutex.withLock { total }
}
