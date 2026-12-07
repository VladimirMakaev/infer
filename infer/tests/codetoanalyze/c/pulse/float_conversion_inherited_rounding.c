/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma STDC FENV_ACCESS ON

// the rounding mode is set by a function of another file, round_up in
// float_conversion_rounding_mode.c

extern void round_up(void);

float rounded_in_current_mode(void) {
  int x = 16777217;
  return (float)x;
}

void inherited_rounding_bad(void) {
  round_up();
  float f = rounded_in_current_mode();
  if (f > 16777216.0f) {
    int* p = 0;
    *p = 1;
  }
}

void inherited_local_rounding_bad(void) {
  round_up();
  int x = 16777217;
  float f = (float)x;
  if (f > 16777216.0f) {
    int* p = 0;
    *p = 1;
  }
}
