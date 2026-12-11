/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.infer;

// The first capture of recaptured/Recaptured.java. Its locals make the attributes of recaptured()
// larger than those of the second version, in recapture/v2.
public class Recaptured {
  public static String recaptured() {
    String firstLocal = "first";
    String secondLocal = firstLocal + "second";
    String thirdLocal = secondLocal + "third";
    return thirdLocal;
  }
}
