/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package kotlin.jvm.internal;

// The Kotlin runtime's box for a captured local variable, as FlowCollectorJava uses it; the test
// classpath has no Kotlin runtime.
public class Ref {
  public static final class IntRef {
    public int element;
  }
}
