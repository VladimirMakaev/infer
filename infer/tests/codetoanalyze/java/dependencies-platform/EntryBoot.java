/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package lib;

public class EntryBoot {
  public static Object get() {
    return support.PlatformSupport.get();
  }

  public static Object getNonNull() {
    return support.PlatformSupport.getNonNull();
  }
}
