/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package app;

import java.util.function.Supplier;
import lib.Helper;
import lib.Library;

class Caller {

  int callerBad() {
    return Library.get().hashCode();
  }

  int callerArgumentBad() {
    return Library.lookup(null);
  }

  int callerOk() {
    return Library.lookup(new Object());
  }

  int helperBad() {
    return Helper.nothing().hashCode();
  }

  int turnedBad() {
    return Library.turnsBad().hashCode();
  }

  int turnedOk() {
    return Library.turnsOk().hashCode();
  }

  int lambdaBad() {
    Supplier<Object> supplier = () -> Library.get();
    return supplier.get().hashCode();
  }
}
