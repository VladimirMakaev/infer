/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package chain;

public class EntryPlatform {
  // the platform class is loaded only while translating this method
  public static Object get() {
    return new java.util.concurrent.atomic.AtomicReference<Object>(null).get();
  }
}
