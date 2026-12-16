/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package my;

import java.util.function.Supplier;

public class Caller {
  int callerBad() {
    return lib.Library.get().hashCode();
  }

  // the class generated for the lambda is the program's own
  int lambdaBad() {
    Supplier<Object> supplier = () -> lib.Library.get();
    return supplier.get().hashCode();
  }
}
