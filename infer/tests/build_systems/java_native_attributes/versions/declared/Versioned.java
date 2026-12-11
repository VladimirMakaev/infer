/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.infer;

// One version of Versioned, captured as a target of its own. VersionClient is compiled against the
// other version, in versions/dependency.
public class Versioned {
  public static native String read();
}
