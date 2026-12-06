/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A procedure that throws or catches an exception is exported as a definition: the exception a
// throw stores into the return variable is written __sil_exn(e).
class Exceptions {
  int field;

  void throwsException() {
    throw new IllegalStateException("thrown");
  }

  int typedCatch(Object o) {
    try {
      return o.hashCode();
    } catch (NullPointerException e) {
      return -1;
    }
  }

  void synchronizedBlock(Object lock) {
    synchronized (lock) {
      field = 1;
    }
  }
}
