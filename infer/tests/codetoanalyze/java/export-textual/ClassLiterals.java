/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A class literal is written __sil_class("C") in the Textual copy, so the procedures that use one
// are exported as definitions.
class ClassLiterals {
  Class<?> classLiteral() {
    return ClassLiterals.class;
  }

  int plain(int x) {
    return x + 1;
  }

  // The native analysis of the --store-textual capture reports the null dereference after the class
  // literal; the next method is its negative control.
  int classLiteralThenNullBad() {
    Class<?> c = ClassLiterals.class;
    Object o = null;
    return o.hashCode() + c.hashCode();
  }

  int classLiteralThenObjectOk() {
    Class<?> c = ClassLiterals.class;
    Object o = new Object();
    return o.hashCode() + c.hashCode();
  }
}
