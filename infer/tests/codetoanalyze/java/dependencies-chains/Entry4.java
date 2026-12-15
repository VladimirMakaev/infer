/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package chain;

public class Entry4 {
  public static Object get() {
    return Tail4.make();
  }
}

// only Entry4's code uses Tail4: the capture loads it while translating Entry4
class Tail4 {
  static Object make() {
    return null;
  }
}
