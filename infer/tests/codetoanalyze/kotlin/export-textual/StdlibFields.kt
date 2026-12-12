/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Each function reads a field of a class declared in kotlin-stdlib, which kotlinc compiles against
// without it being on the classpath kotlinc is given.

// kotlin.text.Charsets.UTF_8
fun charsetsField(): Int = "x".toByteArray(Charsets.UTF_8).size

// kotlin.Unit.INSTANCE
fun unitField(): Any = Unit

// kotlin.jvm.internal.Ref$IntRef.element: a local that a local function captures and changes
fun intRefField(): Int {
  var n = 0
  fun increment() {
    n += 1
  }
  increment()
  return n
}

// control: no field of a kotlin-stdlib class
fun plainControl(n: Int): Int = n + 1
