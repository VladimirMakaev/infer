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

// Classes named like the collectors kotlinc generates for `flow.collect { }`, with a field named
// like a captured variable. Nothing is concluded from names: both stay reported.

class LookalikeOwner {
  suspend fun localCell(flow: Flow<String>) {
    val local = Ref.IntRef()
    flow.collect(`LookalikeOwner$localCell$1`(local))
  }
}

// Constructed a second time, by another class, with a cell that class shares.
class `LookalikeOwner$localCell$1`(private val `$count`: Ref.IntRef) : FlowCollector<String> {
  private val lock = Any()
  private var last = ""

  override suspend fun emit(value: String) {
    `$count`.element++
    synchronized(lock) { last = value }
  }
}

class LookalikeOther {
  private val shared = Ref.IntRef()

  suspend fun sharedCellBad(flow: Flow<String>) {
    flow.collect(`LookalikeOwner$localCell$1`(shared))
  }

  fun readShared(): Int = shared.element
}

class OverridableOwner {
  suspend fun localCell(flow: Flow<String>) {
    val local = Ref.IntRef()
    flow.collect(`OverridableOwner$localCell$1`(local))
  }
}

// emit calls a method of its receiver that a subclass overrides to publish the cell.
open class `OverridableOwner$localCell$1`(@JvmField protected val `$count`: Ref.IntRef) :
    FlowCollector<String> {
  private val lock = Any()
  private var last = ""

  protected open fun beforeUpdate() {}

  final override suspend fun emit(value: String) {
    beforeUpdate()
    `$count`.element++
    synchronized(lock) { last = value }
  }
}

class PublishingCollector : `OverridableOwner$localCell$1`(Ref.IntRef()) {
  @Volatile private var seen: Ref.IntRef? = null

  override fun beforeUpdate() {
    seen = `$count`
  }

  fun readPublished(): Int = seen?.element ?: 0
}
