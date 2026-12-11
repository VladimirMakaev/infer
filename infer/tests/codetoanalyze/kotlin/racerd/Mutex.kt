/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
package kotlinx.coroutines.sync

// The factory of the coroutine mutex of CoroutineMutex.kt, declared where kotlinx.coroutines
// declares it: a class that creates its mutex with `Mutex()` is the only one that has it.
fun Mutex(locked: Boolean = false): Mutex = FreshMutex(locked)

private class FreshMutex(override val isLocked: Boolean) : Mutex {
  override suspend fun lock(owner: Any?) {}

  override fun tryLock(owner: Any?): Boolean = !isLocked

  override fun unlock(owner: Any?) {}
}
