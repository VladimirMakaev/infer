/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// An integer zero and a null pointer constant are equal integer literals that
// hash differently, so whether a stored procedure shares one of them for the
// other depends on how the comparisons meet when the procedure is normalized.
// These pin what each comparison stores, with zero and null in both orders.

extern int global;
extern bool first, second;

void zero_then_null() {
  first = reinterpret_cast<long>(&global) == 0L;
  second = reinterpret_cast<long>(&global) == reinterpret_cast<long>(nullptr);
}

void null_then_zero() {
  first = reinterpret_cast<long>(&global) == reinterpret_cast<long>(nullptr);
  second = reinterpret_cast<long>(&global) == 0L;
}

extern int g17, g38, g120;
extern bool first38, second38, x17, y17, z17, x38, y38, z38, x120, y120, z120;

void case_38() {
  first38 = reinterpret_cast<long>(&g38) == 0L;
  second38 = reinterpret_cast<long>(&g38) == reinterpret_cast<long>(nullptr);
}

void case_17() {
  x17 = reinterpret_cast<long>(&g17) == 0;
  y17 = reinterpret_cast<long>(&g17) == reinterpret_cast<long>(nullptr);
  z17 = reinterpret_cast<long>(&g17) != reinterpret_cast<long>(nullptr);
}

void case_38b() {
  x38 = reinterpret_cast<long>(&g38) == reinterpret_cast<long>(nullptr);
  y38 = reinterpret_cast<long>(&g38) == 0L;
  z38 = reinterpret_cast<long>(&g38) != 0;
}

void case_120() {
  x120 = reinterpret_cast<long>(&g120) == 0L;
  y120 = reinterpret_cast<long>(&g120) == reinterpret_cast<long>(nullptr);
  z120 = reinterpret_cast<long>(&g120) != 5L;
}
