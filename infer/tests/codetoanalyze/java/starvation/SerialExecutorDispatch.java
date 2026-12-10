/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Part of a SerialExecutor.java shape: this subclass inherits SerialDispatchParent.work() and only
// here implements the interface it is called through, from a plain thread.
interface SerialWork {
  void work();
}

class SerialDispatchChild extends SerialDispatchParent implements SerialWork {}

class SerialDispatchInvoker {
  static void invoke(SerialWork work) {
    work.work();
  }

  static void fromThread() {
    new Thread(() -> invoke(new SerialDispatchChild())).start();
  }
}
