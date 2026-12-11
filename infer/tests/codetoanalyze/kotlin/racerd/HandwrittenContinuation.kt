/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
@file:Suppress("INVISIBLE_MEMBER", "INVISIBLE_REFERENCE", "EXPOSED_SUPER_CLASS")

package codetoanalyze.kotlin.racerd

import java.util.concurrent.locks.ReentrantLock
import javax.annotation.concurrent.ThreadSafe
import kotlin.coroutines.Continuation
import kotlin.coroutines.intrinsics.COROUTINE_SUSPENDED
import kotlin.coroutines.jvm.internal.ContinuationImpl

// A continuation written by hand, compiled by kotlinc: the call after the label store does not
// decide the suspension, so arm 1 is reached only by resuming. It is not kotlinc's dispatch, and
// the write in arm 1 races with the locked read.
@ThreadSafe
class HandwrittenContinuationBad(completion: Continuation<Any?>) : ContinuationImpl(completion) {
  private var label = 0
  private var value = 0
  private val lock = ReentrantLock()

  private fun direct(continuation: HandwrittenContinuationBad?) {}

  override fun invokeSuspend(result: Result<Any?>): Any? {
    when (label) {
      0 -> {
        label = 1
        direct(this)
        if (result.getOrNull() != null) return COROUTINE_SUSPENDED
      }
      1 -> value++
    }
    return Unit
  }

  fun lockedReadBad(): Int {
    lock.lock()
    try {
      return value
    } finally {
      lock.unlock()
    }
  }
}

// Hand-written again, and this time the call's result does decide the suspension, but arm 1 calls
// the class's own throwOnFailure, which writes the field, and a second call reaches it without any
// suspension. Only kotlinc's suspend lambdas get their arms cut, so the write is seen.
@ThreadSafe
class HandwrittenPrefix(completion: Continuation<Any?>) : ContinuationImpl(completion) {
  private var label = 0
  private var value = 0
  private val lock = ReentrantLock()

  private fun direct(continuation: Continuation<Any?>): Any? = Unit

  private fun throwOnFailure() {
    value++
  }

  override fun invokeSuspend(result: Result<Any?>): Any? {
    val marker = COROUTINE_SUSPENDED
    when (label) {
      0 -> {
        label = 1
        val returned = direct(this)
        if (returned === marker) return marker
      }
      1 -> throwOnFailure()
      else -> return Unit
    }
    return result
  }

  fun driveBad() {
    invokeSuspend(Result.success(Unit))
    invokeSuspend(Result.success(Unit))
  }

  fun lockedReadBad(): Int {
    lock.lock()
    try {
      return value
    } finally {
      lock.unlock()
    }
  }
}

// The same, with the continuation passed through a local.
@ThreadSafe
class HandwrittenPrefixThroughLocal(completion: Continuation<Any?>) :
    ContinuationImpl(completion) {
  private var label = 0
  private var value = 0
  private val lock = ReentrantLock()

  private fun direct(continuation: Continuation<Any?>): Any? = Unit

  private fun throwOnFailure() {
    value++
  }

  override fun invokeSuspend(result: Result<Any?>): Any? {
    val marker = COROUTINE_SUSPENDED
    val continuation: Continuation<Any?> = this
    when (label) {
      0 -> {
        label = 1
        val returned = direct(continuation)
        if (returned === marker) return marker
      }
      1 -> throwOnFailure()
      else -> return Unit
    }
    return result
  }

  fun driveBad() {
    invokeSuspend(Result.success(Unit))
    invokeSuspend(Result.success(Unit))
  }

  fun lockedReadBad(): Int {
    lock.lock()
    try {
      return value
    } finally {
      lock.unlock()
    }
  }
}
