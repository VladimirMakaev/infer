/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package my;

public class Caller {
  // PlatformSupport.get() returns what a private method of its class returns
  int twoHopBad() {
    return lib.EntryBoot.get().hashCode();
  }

  int twoHopOk() {
    return lib.EntryBoot.getNonNull().hashCode();
  }

  // the library next to rt.jar is captured whole, so Shapes.Empty.area() is found
  int siblingBad() {
    return lib.EntrySibling.get().hashCode();
  }

  // compiled for release 21, so the jar's release 11 entry of VersionedSupport runs
  int versionedOk() {
    return versioned.EntryVersioned.get().hashCode();
  }

  int versionedBaseBad() {
    return versioned.EntryVersioned.getBase().hashCode();
  }
}
