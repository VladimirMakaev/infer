/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// a method named like C++'s std::popcount is not modelled as it
class std {
  static int popcount(int x) {
    return -1;
  }

  static int methodNamedLikeStdPopcountBad(int x) {
    if (std.popcount(x) < 0) {
      Object p = null;
      return p.hashCode();
    }
    return 0;
  }
}
