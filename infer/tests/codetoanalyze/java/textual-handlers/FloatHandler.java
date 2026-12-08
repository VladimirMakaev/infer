/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The entry of a typed catch stores null into the return variable at the type of the result, a
// floating-point type included: the procedure must still read back with its body.

class FloatHandler {

  static float floatHandlerNullDeref_bad() {
    try {
      Object o = null;
      return o.hashCode();
    } catch (IllegalStateException e) {
      return 0f;
    }
  }

  static double doubleHandlerNullDeref_bad() {
    try {
      Object o = null;
      return o.hashCode();
    } catch (IllegalStateException e) {
      return 0.0;
    }
  }

  // an int result, which the round trip already kept
  static int intHandlerNullDeref_bad() {
    try {
      Object o = null;
      return o.hashCode();
    } catch (IllegalStateException e) {
      return 0;
    }
  }

  static float floatHandlerNoDeref_ok() {
    try {
      Object o = new Object();
      return o.hashCode();
    } catch (IllegalStateException e) {
      return 0f;
    }
  }
}
