/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package chain;

public class Entry5 {
  public static Object get() {
    return Tail5.make();
  }
}

// only Entry5's code uses Tail5: the capture loads it while translating Entry5
class Tail5 {
  static Object make() {
    return null;
  }
}
