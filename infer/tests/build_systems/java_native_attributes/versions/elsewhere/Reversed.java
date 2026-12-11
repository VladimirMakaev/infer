/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.infer;

// A different version of Reversed, compiled and never captured: ElsewhereCaller is compiled
// against it.
public class Reversed {
  public static String read() {
    return "constant";
  }
}
