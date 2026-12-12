/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// kotlin.collections.ArrayDeque is declared in kotlin-stdlib, which kotlinc compiles against
// without it being on the classpath kotlinc is given. Only with that library does Infer see that
// the class is a java.util.Collection, and so that add and clear write to the container.
class StdlibArrayDeque {
  private val deque = ArrayDeque<String>()

  @Synchronized fun addLockedOk(value: String) {
    deque.add(value)
  }

  fun addBad(value: String) {
    deque.add(value)
  }

  fun clearBad() {
    deque.clear()
  }
}

// control: the platform's ArrayDeque, which Infer resolves without kotlin-stdlib
class JdkArrayDeque {
  private val deque = java.util.ArrayDeque<String>()

  @Synchronized fun addLockedOk(value: String) {
    deque.add(value)
  }

  fun addBad(value: String) {
    deque.add(value)
  }
}
