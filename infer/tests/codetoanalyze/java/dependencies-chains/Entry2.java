/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package chain;

public class Entry2 {
  public static Object get() {
    return Tail2.make();
  }
}

// only Entry2's code uses Tail2: the capture loads it while translating Entry2
class Tail2 {
  static Object make() {
    return null;
  }
}
