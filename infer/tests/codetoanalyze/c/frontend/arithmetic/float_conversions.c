/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

void constants() {
  int truncated = (int)-2.5;
  int out_of_range = (int)1e30;
  float rounded = 16777217;
  float exact = 16777216;
  float narrowed = 0.1;
  _Bool b = 0.5;
}

void conversions(int i, long l, short s, float f, double d) {
  int truncated = d;
  int explicit_truncated = (int)f;
  float rounded = i;
  double rounded_long = l;
  float exact_short = s;
  double exact_int = i;
  float narrowed = d;
  double widened = f;
  _Bool b = d;
  int twice = (int)(float)i;
}
