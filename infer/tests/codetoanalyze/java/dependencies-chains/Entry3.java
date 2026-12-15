/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package chain;

public class Entry3 {
  public static Object get() {
    return Tail3.make();
  }
}

// only Entry3's code uses Tail3: the capture loads it while translating Entry3
class Tail3 {
  static Object make() {
    return null;
  }
}
