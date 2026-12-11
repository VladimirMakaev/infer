/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.infer;

// The version of Versioned that VersionClient is compiled against: compiled, never captured.
public class Versioned {
  @SourceMarker
  public static String read() {
    return System.getenv("PRIVATE_VALUE");
  }
}
