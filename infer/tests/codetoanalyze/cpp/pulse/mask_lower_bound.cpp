/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Known false positive. A test of masked bits does not bound the value they
// come from: `(a & 0xF0) == 0xF0` implies `a >= 0xF0`, but Pulse does not
// derive it, so a following `a < 0xF0` is still taken. The same contradiction
// written with two inequalities is pruned. The FP_ row disappears when Pulse
// derives a lower bound from an equality on a masked value; the _bad control,
// whose path is feasible (a == 0xF5), must keep reporting.

namespace mask_lower_bound {

unsigned char unknown_mask_byte();

void FP_mask_all_set_then_below_mask_ok() {
  unsigned char a = unknown_mask_byte();
  if ((((int)a) & 0xF0) != 0xF0) {
    return;
  }
  if (((int)a) >= 0xF0) {
    return;
  }
  int* p = nullptr;
  *p = 42;
}

void at_least_mask_then_below_mask_ok() {
  unsigned char a = unknown_mask_byte();
  if (((int)a) < 0xF0) {
    return;
  }
  if (((int)a) >= 0xF0) {
    return;
  }
  int* p = nullptr;
  *p = 42;
}

void mask_all_set_then_at_most_f5_bad() {
  unsigned char a = unknown_mask_byte();
  if ((((int)a) & 0xF0) != 0xF0) {
    return;
  }
  if (((int)a) > 0xF5) {
    return;
  }
  int* p = nullptr;
  *p = 42;
}

} // namespace mask_lower_bound
