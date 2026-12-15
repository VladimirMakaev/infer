/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package chain;

public class EntryNonNull {
  public static Object get() {
    return TailNonNull.make();
  }
}

class TailNonNull {
  static Object make() {
    return new Object();
  }
}
