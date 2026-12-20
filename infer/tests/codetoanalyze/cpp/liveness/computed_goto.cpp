/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// GNU computed goto (labels as values). Both interpreters read bytes until one
// has its low bit set, so pc must point to readable bytes holding such a byte.
namespace computed_goto {

// liveness does not follow computed-goto successors: bb_start is read at charge
long FP_computed_live_ok(const unsigned char* pc) {
  static void* const handlers[] = {&&again, &&charge};
  const unsigned char* bb_start = pc;
  goto* handlers[*pc++ & 1u];
again:
  bb_start = pc;
  goto* handlers[*pc++ & 1u];
charge:
  return pc - bb_start;
}

long direct_live_ok(const unsigned char* pc) {
  const unsigned char* bb_start = pc;
  if (*pc++ & 1u) {
    goto charge;
  }
again:
  bb_start = pc;
  if (*pc++ & 1u) {
    goto charge;
  }
  goto again;
charge:
  return pc - bb_start;
}

int dead_control_bad(int x) {
  int marker = x + 1;
  marker = x - 1;
  return marker;
}

} // namespace computed_goto
