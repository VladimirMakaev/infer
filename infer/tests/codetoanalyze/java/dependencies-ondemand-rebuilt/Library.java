/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package lib;

// The rebuilt version, which Caller is compiled against and captured with as a dependency. The
// program captured the version check_rebuilt.py writes, which shares no method with this one.
public class Library {

  public Library(long tag) {}

  public static Object nullValue() {
    return null;
  }

  public static Object goodValue() {
    return new Object();
  }

  public static int ownBad() {
    Object ref = null;
    return ref.hashCode();
  }
}
