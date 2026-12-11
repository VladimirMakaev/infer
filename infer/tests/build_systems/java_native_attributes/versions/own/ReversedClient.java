/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.infer;

// Captured in the same target as the Reversed it calls, whose read() is a source of taint.
class ReversedClient {
  @SourceMarker
  static native String controlSource();

  static native void publish(String value);

  static void variantBad() {
    publish(Reversed.read());
  }

  static void controlBad() {
    publish(controlSource());
  }

  static void constantOk() {
    publish("public");
  }
}
