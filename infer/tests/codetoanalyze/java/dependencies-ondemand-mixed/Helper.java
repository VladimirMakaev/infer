/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package lib;

// Captured only as a dependency of Caller.
public class Helper {

  public static Object nothing() {
    return null;
  }

  public static int unused() {
    Object ref = null;
    return ref.hashCode();
  }
}
