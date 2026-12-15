/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package chain;

public class Entry0 {
  public static Object get() {
    return Tail0.make();
  }
}

// only Entry0's code uses Tail0: the capture loads it while translating Entry0
class Tail0 {
  static Object make() {
    return null;
  }
}
