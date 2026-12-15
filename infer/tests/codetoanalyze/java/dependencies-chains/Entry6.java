/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package chain;

public class Entry6 {
  public static Object get() {
    return Tail6.make();
  }
}

// only Entry6's code uses Tail6: the capture loads it while translating Entry6
class Tail6 {
  static Object make() {
    return null;
  }
}
