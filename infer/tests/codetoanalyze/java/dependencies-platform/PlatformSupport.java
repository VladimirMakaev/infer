/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package support;

// On the boot class path: a platform class, of which only what library code reaches is captured.
public class PlatformSupport {
  public static Object get() {
    return leaf();
  }

  public static Object getNonNull() {
    return leafNonNull();
  }

  private static Object leaf() {
    return null;
  }

  private static Object leafNonNull() {
    return new Object();
  }
}
