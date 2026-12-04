/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Each explicit conversion to bool whose value is used is the truth value of
// its operand; an implicit one, or one that is only tested, is not translated.
bool explicit_conversions(int i, long l) {
  bool c_style = (bool)i;
  bool static_cast_b = static_cast<bool>(i);
  bool functional = bool(l);
  return c_style && static_cast_b && functional;
}

int implicit_conversions(int i) {
  bool b = i;
  if (i) {
    return b;
  }
  return 0;
}

int tested_conversions(int i, long l) {
  if (static_cast<bool>(i)) {
    return 1;
  }
  while ((bool)l) {
    l--;
  }
  return bool(i) ? 2 : 0;
}
