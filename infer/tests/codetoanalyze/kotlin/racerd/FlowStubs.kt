/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
package kotlinx.coroutines.flow

// The parts of kotlinx.coroutines' Flow API the tests use, declared as the library declares them:
// the test classpath has no coroutine library. FlowCollector is a fun interface and collect is a
// member of Flow, so `flow.collect { }` compiles to a SAM-converted collector class.

fun interface FlowCollector<in T> {
  suspend fun emit(value: T)
}

interface Flow<out T> {
  suspend fun collect(collector: FlowCollector<T>)
}
