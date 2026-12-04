/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

void integral_cast() {
  int a;
  int b = ((char)a) + 2;
}

struct object {
  int field;
};

void pointer_cast() {
  void* obj;
  int f = ((struct object*)obj)->field;
}

// an explicit conversion to _Bool is the truth value of its operand; an
// implicit one, or one that is only tested, is not translated
_Bool bool_conversions(int a) {
  _Bool explicit_b = (_Bool)a;
  _Bool implicit_b = a;
  if ((_Bool)a) {
    return explicit_b && implicit_b;
  }
  return 0;
}
