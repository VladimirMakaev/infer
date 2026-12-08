/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package kotlinx.coroutines.flow;

import kotlin.coroutines.Continuation;
import kotlin.jvm.internal.Ref;

// kotlinx.coroutines' Flow API as Java calls it: a suspending function takes a continuation.
interface FlowCollector<T> {
  Object emit(T value, Continuation<Object> continuation);
}

interface Flow<T> {
  Object collect(FlowCollector<T> collector, Continuation<Object> completion);
}

/*
 * A collector written in Java is not one kotlinc generated, although javac names its anonymous
 * classes alike (FlowCollectorJava$1): what RacerD accepts as a local cell of a Kotlin collector
 * does not extend to it, and both collectors below stay reported in their emit.
 */
public class FlowCollectorJava {
  private final Object lock = new Object();
  private final Ref.IntRef shared = new Ref.IntRef();
  private String sink;

  public int readShared() {
    return shared.element;
  }

  // the cell is the class's own, which readShared reads
  public Object sharedCellCollectorBad(Flow<String> flow, Continuation<Object> completion) {
    return flow.collect(
        new FlowCollector<String>() {
          private final Ref.IntRef cell = shared;

          @Override
          public Object emit(String value, Continuation<Object> continuation) {
            cell.element++;
            synchronized (lock) {
              sink = value;
            }
            return null;
          }
        },
        completion);
  }

  // the cell is local, but the collector is Java's
  public Object FP_localCellCollectorOk(Flow<String> flow, Continuation<Object> completion) {
    final Ref.IntRef cell = new Ref.IntRef();
    return flow.collect(
        new FlowCollector<String>() {
          @Override
          public Object emit(String value, Continuation<Object> continuation) {
            cell.element++;
            synchronized (lock) {
              sink = value;
            }
            return null;
          }
        },
        completion);
  }
}
