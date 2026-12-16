/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package app;

import lib.Library;

class Caller {

  int callerBad() {
    return Library.nullValue().hashCode();
  }

  int callerOk() {
    return Library.goodValue().hashCode();
  }
}
