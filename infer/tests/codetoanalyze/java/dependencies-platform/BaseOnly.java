/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package versioned;

// In the multi-release jar with no entry for any release but its base one.
class BaseOnly {
  static Object get() {
    return null;
  }
}
