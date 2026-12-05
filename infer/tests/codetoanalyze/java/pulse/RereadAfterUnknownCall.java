/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.infer;

// An unknown call does not change the fields of its Java arguments, so a field a callee reads
// after one is the caller's value, as when the code is in one procedure.
public class RereadAfterUnknownCall {

  interface Toucher {
    void touch(Holder h); // no implementation: an unknown call
  }

  static class Holder {
    Object v;
  }

  Toucher t;

  Object getAfterTouch(Holder h) {
    t.touch(h);
    return h.v;
  }

  void touchThenRead(Holder h) {
    t.touch(h);
    Object unused = h.v;
  }

  int returnedAfterUnknownCallBad() {
    Holder h = new Holder();
    h.v = null;
    Object x = getAfterTouch(h);
    return x.hashCode();
  }

  int fieldAfterReaderBad() {
    Holder h = new Holder();
    h.v = null;
    touchThenRead(h);
    return h.v.hashCode();
  }

  int unchangedAfterReaderOk() {
    Holder h = new Holder();
    Object o = new Object();
    h.v = o;
    touchThenRead(h);
    if (h.v != o) {
      Object n = null;
      return n.hashCode();
    }
    return 0;
  }
}
