/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
import java.io.FileOutputStream

// Each function reads a field of a class declared in kotlin-stdlib, which kotlinc compiles against
// without it being on the classpath kotlinc is given. With that library the classes are no longer
// empty placeholders to Infer; the leaks are reported either way.

// kotlin.text.Charsets.UTF_8
fun charsetsLeakBad(path: String) {
  val out = FileOutputStream(path)
  out.write("x".toByteArray(Charsets.UTF_8))
}

fun charsetsNoResourceOk(): Int = "x".toByteArray(Charsets.UTF_8).size

// kotlin.jvm.internal.Ref$IntRef.element: a local that a lambda captures and changes
fun intRefLeakBad(path: String): Int {
  var n = 0
  val inc = { n += 1 }
  inc()
  val out = FileOutputStream(path)
  out.write(n)
  return n
}

// kotlin.Unit.INSTANCE
fun unitLeakBad(path: String): Any {
  val unit: Any = Unit
  val out = FileOutputStream(path)
  out.write(1)
  return unit
}

// control: the same leak, with no field of a kotlin-stdlib class
fun plainLeakBad(path: String) {
  val out = FileOutputStream(path)
  out.write(1)
}
