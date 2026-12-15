/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package versioned;

// The release 11 entry of the multi-release jar for the class VersionedSupport.java defines: a
// class that is not public can be in a file of another name, so both are sources here.
class VersionedSupport {
  static Object get() {
    return new Object();
  }
}
