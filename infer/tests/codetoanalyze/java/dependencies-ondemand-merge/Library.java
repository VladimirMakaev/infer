/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package lib;

// Captured first as a program of its own, then again as a dependency of Caller: it stays a program.
public class Library {
  public static Object get() {
    return null;
  }

  // nothing calls it, but its capture as a program makes it a target, and its issues reported
  public static int ownBad() {
    Object o = null;
    return o.hashCode();
  }
}
