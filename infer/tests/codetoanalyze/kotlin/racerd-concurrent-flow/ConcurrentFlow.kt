/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
package codetoanalyze.kotlin.racerd

import kotlin.coroutines.Continuation
import kotlin.coroutines.EmptyCoroutineContext
import kotlin.coroutines.startCoroutine
import kotlinx.coroutines.flow.Flow
import kotlinx.coroutines.flow.FlowCollector

// A program with a Flow implementation that runs its collector on two threads at once, against
// what kotlinx.coroutines documents (emit "should not be invoked concurrently"). A call to
// Flow.collect may reach it, so a local var captured by a collector is shared between the threads,
// even when the collector and its cell never leave the method creating them (kotlin/racerd has the
// same collector in a program whose Flow implementations call emit one at a time).
class ConcurrentFlow : Flow<String> {
  override suspend fun collect(collector: FlowCollector<String>) {
    fun start(value: String): Thread =
        Thread {
              val emit: suspend () -> Unit = { collector.emit(value) }
              emit.startCoroutine(
                  object : Continuation<Unit> {
                    override val context = EmptyCoroutineContext

                    override fun resumeWith(result: Result<Unit>) {
                      result.getOrThrow()
                    }
                  })
            }
            .also { it.start() }
    val left = start("left")
    val right = start("right")
    left.join()
    right.join()
  }
}

class ConcurrentFlowCollect {
  private var last: String? = null
  private val lock = Object()

  // the two threads of ConcurrentFlow race on `count`
  suspend fun collectLambdaBad(flow: Flow<String>) {
    var count = 0
    flow.collect { d ->
      count++
      synchronized(lock) { last = d }
    }
  }

  suspend fun collectOnConcurrentFlow() {
    collectLambdaBad(ConcurrentFlow())
  }
}
