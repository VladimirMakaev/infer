/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package lib;

// Captured from source as a program, and again from its class file as a dependency of Caller.
// check_mixed_captures.py also builds an earlier version, which swaps the bodies of turnsBad()
// and turnsOk().
public class Library {

  public static Object get() {
    return null;
  }

  public static int ownBad() {
    Object ref = null;
    return ref.hashCode();
  }

  public static int lookup(Object key) {
    return key.hashCode();
  }

  public static Object turnsBad() {
    return null;
  }

  public static Object turnsOk() {
    return new Object();
  }
}
