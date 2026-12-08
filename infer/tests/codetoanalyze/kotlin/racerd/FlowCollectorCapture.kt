/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
package codetoanalyze.kotlin.racerd

import kotlin.jvm.internal.Ref
import kotlinx.coroutines.flow.Flow
import kotlinx.coroutines.flow.FlowCollector

// A local `var` captured by the body of `flow.collect { }` becomes a kotlin.jvm.internal.Ref$*
// cell held in a field of the collector class kotlinc generates, so reading the variable in the
// body is an access to `this.$first.element` in the collector's emit. The lock in the body makes
// the collector look concurrent. The cell is the method's own local when the method allocates it
// and the collector, hands the collector to Flow.collect and nothing else, and the collector's own
// methods keep the cell and themselves: Flow.collect calls emit sequentially, provided every Flow
// implementation of the program does. Those below only emit to their collector or hand it to
// another Flow; kotlin/racerd-concurrent-flow is a program with one that does not.

// The shape of the collect extension of kotlinx.coroutines before 1.6: inlining copies the object
// into the caller under a new name.
suspend inline fun <T> Flow<T>.collectInline(crossinline action: suspend (T) -> Unit) =
    collect(
        object : FlowCollector<T> {
          override suspend fun emit(value: T) = action(value)
        })

// A method named collect on another type promises nothing about how it calls emit: this one keeps
// the collector, and emitAgain can call it while collect does.
class NotAFlow {
  private var kept: FlowCollector<String>? = null

  suspend fun collect(collector: FlowCollector<String>) {
    kept = collector
    collector.emit("a")
  }

  suspend fun emitAgain() {
    kept?.emit("b")
  }
}

class RepeatingFlow(private val value: String) : Flow<String> {
  override suspend fun collect(collector: FlowCollector<String>) {
    repeat(3) { collector.emit(value) }
  }
}

class ThenFlow(private val first: Flow<String>, private val last: String) : Flow<String> {
  override suspend fun collect(collector: FlowCollector<String>) {
    first.collect(collector)
    collector.emit(last)
  }
}

class FlowCollectorCapture {

  private var last: String? = null
  private val lock = Object()
  private var stash: FlowCollector<String>? = null
  private var stashBlock: (suspend () -> Unit)? = null
  private val shared = Ref.IntRef()
  @Volatile private var published: Ref.IntRef? = null
  @Volatile private var pending: (() -> Unit)? = null
  @Volatile private var pendingSuspend: (suspend () -> Unit)? = null

  private suspend fun hop(x: Int): Int = x + 1

  private fun runSuspending(block: suspend () -> Unit) = block

  private fun keep(c: FlowCollector<String>) {
    synchronized(lock) { stash = c }
  }

  // What the escaping controls below hand out can be used from here, concurrently with the flow.
  suspend fun emitStashed(value: String) {
    stash?.emit(value)
  }

  suspend fun runStashedBlock() {
    stashBlock?.invoke()
  }

  fun readShared(): Int = shared.element

  fun readPublished(): Int = published?.element ?: 0

  fun runPending() {
    pending?.invoke()
  }

  suspend fun runPendingSuspend() {
    pendingSuspend?.invoke()
  }

  class Holder(var count: Int)

  // The reported shape: a lambda passed to Flow.collect.
  suspend fun collectLambdaOk(flow: Flow<String>) {
    var first = true
    flow.collect { d ->
      if (first) {
        first = false
      }
      synchronized(lock) { last = d }
    }
  }

  // The same with an explicit object.
  suspend fun collectObjectOk(flow: Flow<String>) {
    var first = true
    flow.collect(
        object : FlowCollector<String> {
          override suspend fun emit(value: String) {
            if (first) {
              first = false
            }
            synchronized(lock) { last = value }
          }
        })
  }

  // LIMITATION: the object copied out of an inline function gets a public constructor, which code
  // of any package may call, so this creation site cannot be shown to be the only one.
  suspend fun FP_collectInlineOk(flow: Flow<String>) {
    var first = true
    flow.collectInline { d ->
      if (first) {
        first = false
      }
      synchronized(lock) { last = d }
    }
  }

  // Cell and collector allocated by a suspending lambda's resume method.
  fun collectInSuspendLambdaOk(flow: Flow<String>) = runSuspending {
    var first = true
    flow.collect { d ->
      if (first) {
        first = false
      }
      synchronized(lock) { last = d }
    }
  }

  // The collector suspends, so its emit has a continuation of its own.
  suspend fun suspendInCollectorOk(flow: Flow<String>) {
    var count = 0
    flow.collect { d ->
      count += hop(1)
      synchronized(lock) { last = d }
    }
  }

  // The cell may be written before the collector exists.
  suspend fun cellWrittenBeforeCollectOk(flow: Flow<String>, start: Int) {
    var count = 0
    if (start > 0) {
      count = start
    }
    flow.collect { d ->
      count += 1
      synchronized(lock) { last = d }
    }
  }

  // The program's own Flow implementations call emit one at a time.
  suspend fun collectProgramFlowOk() {
    collectLambdaOk(ThenFlow(RepeatingFlow("a"), "b"))
  }

  // CONTROLS, true positives: the collector or the cell escapes, or the state is the program's.

  fun collectorReturnedBad(): FlowCollector<String> {
    var first = true
    return FlowCollector { d ->
      if (first) {
        first = false
      }
      synchronized(lock) { last = d }
    }
  }

  fun collectorStoredInFieldBad() {
    var first = true
    stash = FlowCollector { d ->
      if (first) {
        first = false
      }
      synchronized(lock) { last = d }
    }
  }

  suspend fun collectorPassedElsewhereBad(flow: Flow<String>) {
    var first = true
    val c = FlowCollector<String> { d ->
      if (first) {
        first = false
      }
      synchronized(lock) { last = d }
    }
    keep(c)
    flow.collect(c)
  }

  // The object hands itself out from emit, so others can call emit while the flow does.
  suspend fun collectorPublishesItselfBad(flow: Flow<String>) {
    var first = true
    flow.collect(
        object : FlowCollector<String> {
          override suspend fun emit(value: String) {
            if (first) {
              first = false
            }
            synchronized(lock) { stash = this }
          }
        })
  }

  suspend fun collectNotOnFlowBad(notAFlow: NotAFlow) {
    var first = true
    notAFlow.collect { d ->
      if (first) {
        first = false
      }
      synchronized(lock) { last = d }
    }
  }

  // The cell is also captured by a lambda that is stored, and can run during the collect.
  suspend fun cellSharedWithStoredLambdaBad(flow: Flow<String>) {
    var count = 0
    stashBlock = runSuspending { count += 5 }
    flow.collect { d ->
      count += 1
      synchronized(lock) { last = d }
    }
  }

  // The cell belongs to the enclosing method; every run of the returned lambda shares it.
  fun cellFromEnclosingMethodBad(flow: Flow<String>): suspend () -> Unit {
    var count = 0
    return runSuspending {
      flow.collect { d ->
        count += 1
        synchronized(lock) { last = d }
      }
    }
  }

  // The object's own property holds the class's cell, which readShared reads.
  suspend fun sharedFieldBad(flow: Flow<String>) {
    flow.collect(
        object : FlowCollector<String> {
          private val cell = shared

          override suspend fun emit(value: String) {
            cell.element++
            synchronized(lock) { last = value }
          }
        })
  }

  // emit publishes the captured cell.
  suspend fun publishCellBad(flow: Flow<String>) {
    val cell = Ref.IntRef()
    flow.collect(
        object : FlowCollector<String> {
          override suspend fun emit(value: String) {
            published = cell
            cell.element++
            synchronized(lock) { last = value }
          }
        })
  }

  // emit publishes a lambda capturing the variable.
  suspend fun publishLambdaBad(flow: Flow<String>) {
    var count = 0
    flow.collect { d ->
      pending = { count++ }
      count++
      synchronized(lock) { last = d }
    }
  }

  // The same with a suspending lambda.
  suspend fun publishSuspendLambdaBad(flow: Flow<String>) {
    var count = 0
    flow.collect(
        object : FlowCollector<String> {
          override suspend fun emit(value: String) {
            pendingSuspend = { count++ }
            count++
            synchronized(lock) { last = value }
          }
        })
  }

  suspend fun capturedObjectWriteBad(flow: Flow<String>, h: Holder) {
    flow.collect { d ->
      h.count += 1
      synchronized(lock) { last = d }
    }
  }

  // LIMITATIONS: safe, but beyond the creation-site check, which only accepts a cell kept in local
  // variables and untouched once the collector exists, an anonymous collector class allocated once
  // and handed to Flow.collect once, and at most four local copies of either.

  suspend fun FP_cellReadAfterCollectOk(flow: Flow<String>): Int {
    var count = 0
    flow.collect { d ->
      count += 1
      synchronized(lock) { last = d }
    }
    return count
  }

  suspend fun FP_cellSharedBySequentialCollectorsOk(flow: Flow<String>) {
    var count = 0
    flow.collect { d ->
      count += 1
      synchronized(lock) { last = d }
    }
    flow.collect { d ->
      count += 2
      synchronized(lock) { last = d }
    }
  }

  suspend fun FP_collectorCreatedInLoopOk(flows: List<Flow<String>>) {
    var first = true
    for (flow in flows) {
      flow.collect { d ->
        if (first) {
          first = false
        }
        synchronized(lock) { last = d }
      }
    }
  }

  // The cell lives across an earlier suspension, so kotlinc stores it in the continuation and
  // reloads it on resumption.
  suspend fun FP_cellLiveAcrossSuspensionOk(flow: Flow<String>) {
    var first = true
    hop(1)
    flow.collect { d ->
      if (first) {
        first = false
      }
      synchronized(lock) { last = d }
    }
  }

  suspend fun FP_localNamedCollectorClassOk(flow: Flow<String>) {
    var first = true
    class Local : FlowCollector<String> {
      override suspend fun emit(value: String) {
        if (first) {
          first = false
        }
        synchronized(lock) { last = value }
      }
    }
    flow.collect(Local())
  }

  suspend fun FP_collectorThroughManyLocalsOk(flow: Flow<String>) {
    var first = true
    val c1 = FlowCollector<String> { d ->
      if (first) {
        first = false
      }
      synchronized(lock) { last = d }
    }
    val c2 = c1
    val c3 = c2
    val c4 = c3
    val c5 = c4
    flow.collect(c5)
  }

  // An object in an inline function is not copied when inlined, so a caller in the same class
  // allocates the same class: two creation sites.
  private suspend inline fun FP_inlinedAtTwoCreationSitesOk(flow: Flow<String>) {
    var first = true
    flow.collect(
        object : FlowCollector<String> {
          override suspend fun emit(value: String) {
            if (first) {
              first = false
            }
            synchronized(lock) { last = value }
          }
        })
  }

  suspend fun callsInlinedCollectorOk(flow: Flow<String>) {
    FP_inlinedAtTwoCreationSitesOk(flow)
  }
}
