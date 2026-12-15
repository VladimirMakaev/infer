/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package chain;

public class Entry1 {
  public static Object get() {
    return Tail1.make();
  }
}

// only Entry1's code uses Tail1: the capture loads it while translating Entry1
class Tail1 {
  static Object make() {
    return null;
  }
}
