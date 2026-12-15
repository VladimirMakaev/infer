/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package chain;

public class Entry7 {
  public static Object get() {
    return Tail7.make();
  }
}

// only Entry7's code uses Tail7: the capture loads it while translating Entry7
class Tail7 {
  static Object make() {
    return null;
  }
}
