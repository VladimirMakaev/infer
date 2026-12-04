/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Constructs Textual cannot express yet must not abort a capture with
// --store-textual: the procedures that use them are exported as declarations.
class Unsupported {
  void throwsException() {
    throw new IllegalStateException("unsupported");
  }

  Class<?> classLiteral() {
    return Unsupported.class;
  }

  int plain(int x) {
    return x + 1;
  }

  // The class literal makes the Textual copy of the next two methods a declaration; the native
  // analysis of the same capture still sees both bodies.
  int classLiteralThenNullBad() {
    Class<?> c = Unsupported.class;
    Object o = null;
    return o.hashCode() + c.hashCode();
  }

  int classLiteralThenObjectOk() {
    Class<?> c = Unsupported.class;
    Object o = new Object();
    return o.hashCode() + c.hashCode();
  }
}
