/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// __builtin_bit_cast of an lvalue to a class keeps the operand's address and
// gives it the TARGET type: the stores below initialise a [Wide] and a [Pair],
// not a [Pair] and an integer. The address is marked with the operand's type,
// [(Wide)(Pair*)n$2], for the analyses to check the read of the operand.

struct Pair {
  unsigned a, b;
};

struct Wide {
  unsigned long long w;
};

unsigned long long struct_to_struct(Pair p) {
  Wide w = __builtin_bit_cast(Wide, p);
  return w.w;
}

unsigned scalar_to_struct(unsigned long long x) {
  Pair p = __builtin_bit_cast(Pair, x);
  return p.a;
}

unsigned same_class(Pair p) {
  Pair q = __builtin_bit_cast(Pair, p);
  return q.a;
}
