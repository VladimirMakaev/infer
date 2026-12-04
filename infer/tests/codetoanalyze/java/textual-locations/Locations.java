/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The reports of the round trip name this file and these lines, as the native ones do.

class Locations {

  int f;

  int derefNullBad() {
    Locations o = null;
    return o.f;
  }

  int derefOk(Locations o) {
    return o == null ? 0 : o.f;
  }
}
