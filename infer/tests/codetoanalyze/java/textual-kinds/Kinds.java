/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

class Kinds {
  static int kinds(byte b, char c, short s, int i, long l, boolean z, float f, double d) {
    return i;
  }

  static long widen(int i) {
    return (long) i;
  }

  static double toDouble(float f) {
    return (double) f;
  }

  static char toChar(int i) {
    return (char) i;
  }
}
