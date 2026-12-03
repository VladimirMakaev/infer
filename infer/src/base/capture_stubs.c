/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <caml/mlvalues.h>

/* capture_address_hash v: a hash of the address of [v], as a hint for the intern memo of
   CaptureWire. The GC may move [v]; a hit is always confirmed with physical equality. */
value capture_address_hash(value v) {
  uintnat a = (uintnat)v;
  return Val_long((a >> 3) ^ (a >> 13));
}
