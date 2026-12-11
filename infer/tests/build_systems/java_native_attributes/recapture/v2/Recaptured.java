/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.infer;

// The second capture of recaptured/Recaptured.java, merged into the capture that holds the first:
// recaptured() now returns null.
public class Recaptured {
  public static String recaptured() {
    return null;
  }

  static int recapturedBad() {
    return recaptured().length();
  }
}
