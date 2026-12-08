/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package kotlin.coroutines;

// The continuation parameter of a suspending function seen from Java, as FlowCollectorJava uses
// it; the test classpath has no Kotlin runtime.
public interface Continuation<T> {}
