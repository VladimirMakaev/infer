/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package lib;

// Compiled apart and given to javac on the classpath: a dependency of the program.
public class Helper {
  public static Object get() {
    return null;
  }

  public static Object getNonNull() {
    return new Object();
  }

  // the program calls it; the dereference is the library's own
  public static int reached() {
    Object o = null;
    return o.hashCode();
  }

  // nothing in the program calls it
  public static int unused() {
    Object o = null;
    return o.hashCode();
  }
}
