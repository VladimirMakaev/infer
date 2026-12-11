/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.infer;

// Captured with ReversedClient, which calls it. Another target is compiled against a different
// Reversed, in versions/elsewhere.
public class Reversed {
  @SourceMarker
  public static native String read();
}
