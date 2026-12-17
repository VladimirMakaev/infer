/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.infer;

// A shift uses only the low 6 bits (long) or 5 bits (int) of its amount (JLS 15.19).
public class ShiftAmount {

  private static void longShiftBy64Ok() {
    long value = 1L;
    int amount = 64;
    Object o = null;
    if ((value << amount) != 1L) {
      o.hashCode();
    }
  }

  private static void longShiftBy64Bad() {
    long value = 1L;
    int amount = 64;
    Object o = null;
    if ((value << amount) == 1L) {
      o.hashCode();
    }
  }

  private static void longShiftByMinusOneOk() {
    long value = 1L;
    int amount = -1;
    Object o = null;
    // shifts by 63: Long.MIN_VALUE
    if ((value << amount) >= 0L) {
      o.hashCode();
    }
  }

  private static void longShiftRightBy64Ok() {
    long value = 256L;
    int amount = 64;
    Object o = null;
    if ((value >> amount) != 256L) {
      o.hashCode();
    }
  }

  private static void intShiftBy63WrapsToZeroBad() {
    int value = 2;
    int amount = 63;
    Object o = null;
    if ((value << amount) == 0) {
      o.hashCode();
    }
  }

  private static void intShiftBy63IntoSignBitBad() {
    int value = 1;
    int amount = 63;
    Object o = null;
    if ((value << amount) < 0) {
      o.hashCode();
    }
  }

  private static void intShiftBy63IntoSignBitOk() {
    int value = 1;
    int amount = 63;
    Object o = null;
    if ((value << amount) >= 0) {
      o.hashCode();
    }
  }

  private static void intLiteralShiftBy63IntoSignBitBad() {
    int value = 1;
    Object o = null;
    if ((value << 63) < 0) {
      o.hashCode();
    }
  }

  private static void intShiftBy3Bad() {
    int value = 1;
    int amount = 3;
    Object o = null;
    if ((value << amount) == 8) {
      o.hashCode();
    }
  }
}
