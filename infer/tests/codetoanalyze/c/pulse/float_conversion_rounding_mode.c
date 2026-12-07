/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <fenv.h>

#pragma STDC FENV_ACCESS ON

// this translation unit can change the rounding mode, so an inexact conversion has every outcome
// that a rounding direction gives

static float rounded_upward(void) {
  fesetround(FE_UPWARD);
  int x = 16777217;
  return (float)x;
}

void upward_rounding_bad(void) {
  float f = rounded_upward();
  if (f > 16777216.0f) {
    int* p = 0;
    *p = 1;
  }
}

void downward_rounding_bad(void) {
  fesetround(FE_DOWNWARD);
  int x = 16777217;
  float f = (float)x;
  if (f == 16777216.0f) {
    int* p = 0;
    *p = 1;
  }
}

void any_rounding_bounds_ok(void) {
  int x = 16777217;
  float f = (float)x;
  if (f < 16777216.0f || f > 16777218.0f) {
    int* p = 0;
    *p = 1;
  }
}

void exact_conversion_ok(void) {
  int x = 16777216;
  float f = (float)x;
  if (f != 16777216.0f) {
    int* p = 0;
    *p = 1;
  }
}

void round_up(void) { fesetround(FE_UPWARD); }

void changed_rounding_bad(void) {
  int x = 16777217;
  fesetround(FE_DOWNWARD);
  float a = (float)x;
  fesetround(FE_UPWARD);
  float b = (float)x;
  if (b != a) {
    int* p = 0;
    *p = 1;
  }
}

// FP: the two conversions have either result each, independently
void FP_changed_rounding_unreachable_ok(void) {
  int x = 16777217;
  fesetround(FE_DOWNWARD);
  float a = (float)x;
  fesetround(FE_UPWARD);
  float b = (float)x;
  if (b == a) {
    int* p = 0;
    *p = 1;
  }
}
