/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.infer;

// Compiled against versions/dependency, whose Versioned.read() is a source of taint. Another
// target captures a different Versioned whose read() is a plain native method.
class VersionClient {
  @SourceMarker
  static native String controlSource();

  static native void publish(String value);

  static void variantBad() {
    publish(Versioned.read());
  }

  static void taintControlBad() {
    publish(controlSource());
  }

  static void constantOk() {
    publish("public");
  }
}
