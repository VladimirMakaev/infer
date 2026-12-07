/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

void literal_conversions() {
  int i = (int)2.5;
  long l = -7.75;
  _Bool b = 0.5;
  int f = (int)16777217.0f;
  // 1073741952 whether double is binary64 or binary32
  long d = (long)1073741952.0;
  // not folded: 16777216 if double is binary32
  long e = (long)16777217.0;
  // not folded: converted to float, which rounds 16777219 to 16777220
  int r = (int)(float)((int)3.5 + 16777216);
}

void explicit_conversions(double d) {
  int i = (int)d;
  _Bool b = (_Bool)d;
  float f = (float)d;
}

void implicit_conversions(double d) {
  int i = d;
  float f = d;
}
