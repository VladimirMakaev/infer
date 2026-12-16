/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.kotlin.racerd

import java.util.concurrent.atomic.AtomicReference
import javax.annotation.concurrent.ThreadSafe

// Once-only initialisation, as in java/racerd/OnceInit.java. Double-checked locking on a plain
// property is a real race and is reported; a @Volatile property or an atomic is not. Lock-then-read
// is race-free (every reader takes the monitor before its read) but is reported as well: FP_.

class OnceInitRes

object OnceInitLateinit {
  private lateinit var res: OnceInitRes

  // FP: every caller locks the object before the read, so the only write happens-before it
  fun FP_lockThenReadLateinitOk(): OnceInitRes {
    synchronized(this) {
      if (!::res.isInitialized) {
        res = OnceInitRes()
      }
    }
    return res
  }
}

object OnceInitVolatileLateinit {
  @Volatile private lateinit var res: OnceInitRes

  fun lockThenReadVolatileLateinitOk(): OnceInitRes {
    synchronized(this) {
      if (!::res.isInitialized) {
        res = OnceInitRes()
      }
    }
    return res
  }
}

object OnceInitDoubleChecked {
  private var res: OnceInitRes? = null

  fun doubleCheckedBad(): OnceInitRes =
      res ?: synchronized(this) { res ?: OnceInitRes().also { res = it } }
}

object OnceInitVolatileDoubleChecked {
  @Volatile private var res: OnceInitRes? = null

  fun doubleCheckedVolatileOk(): OnceInitRes =
      res ?: synchronized(this) { res ?: OnceInitRes().also { res = it } }
}

class OnceInitCompanion private constructor() {
  companion object {
    private var instance: OnceInitCompanion? = null

    fun getInstanceBad(): OnceInitCompanion =
        instance ?: synchronized(this) { instance ?: OnceInitCompanion().also { instance = it } }
  }
}

class OnceInitVolatileCompanion private constructor() {
  companion object {
    @Volatile private var instance: OnceInitVolatileCompanion? = null

    fun getInstanceOk(): OnceInitVolatileCompanion =
        instance
            ?: synchronized(this) {
              instance ?: OnceInitVolatileCompanion().also { instance = it }
            }
  }
}

@ThreadSafe
object OnceInitAtomic {
  private val ref = AtomicReference<OnceInitRes>()

  fun compareAndSetAtomicOk(): OnceInitRes {
    val current = ref.get()
    if (current != null) return current
    ref.compareAndSet(null, OnceInitRes())
    return ref.get()
  }
}
