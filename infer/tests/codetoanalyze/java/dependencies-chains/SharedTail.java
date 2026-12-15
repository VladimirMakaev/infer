/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// a library class in a namespace the platform shares, loaded only while translating EntryShared
package javax.inject;

public class SharedTail {
  public static Object make() {
    return null;
  }
}
