/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
package codetoanalyze.kotlin.pulse

// Every function with a non-null reference parameter starts with the stdlib's parameter check, a
// call with no summary. It does not change the argument's fields, so what such a function reads
// from them is the caller's value.

class RereadHolder {
  @JvmField var v: Any? = null
}

fun readV(h: RereadHolder): Any? = h.v

fun peekV(h: RereadHolder) {
  val unused = h.v
}

fun returnedFromReaderBad(): Int {
  val h = RereadHolder()
  h.v = null
  val x = readV(h)
  return x!!.hashCode()
}

fun fieldAfterReaderBad(): Int {
  val h = RereadHolder()
  h.v = null
  peekV(h)
  return h.v!!.hashCode()
}

fun unchangedAfterReaderOk(): Int {
  val h = RereadHolder()
  val o = Any()
  h.v = o
  peekV(h)
  if (h.v !== o) {
    val n: Any? = null
    return n!!.hashCode()
  }
  return 0
}
