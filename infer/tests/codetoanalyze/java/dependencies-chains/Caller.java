/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package my;

// Each chain is two calls deep in classes compiled apart and given on the classpath. With
// --dependencies their code is captured, the classes that code uses included, so the null that
// TailN.make() returns is seen here.
public class Caller {

  int chain0Bad() {
    return chain.Entry0.get().hashCode();
  }

  int chain1Bad() {
    return chain.Entry1.get().hashCode();
  }

  int chain2Bad() {
    return chain.Entry2.get().hashCode();
  }

  int chain3Bad() {
    return chain.Entry3.get().hashCode();
  }

  int chain4Bad() {
    return chain.Entry4.get().hashCode();
  }

  int chain5Bad() {
    return chain.Entry5.get().hashCode();
  }

  int chain6Bad() {
    return chain.Entry6.get().hashCode();
  }

  int chain7Bad() {
    return chain.Entry7.get().hashCode();
  }

  int chainNonNullOk() {
    return chain.EntryNonNull.get().hashCode();
  }

  int oneHopBad() {
    return chain.Direct.get().hashCode();
  }

  int sharedNamespaceBad() {
    return chain.EntryShared.get().hashCode();
  }

  // the platform method that library code calls is captured too
  int platformCalleeBad() {
    return chain.EntryPlatform.get().hashCode();
  }
}
