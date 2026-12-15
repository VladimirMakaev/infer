/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package versioned;

public class EntryVersioned {
  public static Object get() {
    return VersionedSupport.get();
  }

  public static Object getBase() {
    return BaseOnly.get();
  }
}
