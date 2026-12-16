/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package my;

import lib.Helper;

public class Caller {
  // the null comes from a library method, analysed as a callee
  int callerBad() {
    return Helper.get().hashCode();
  }

  int callerOk() {
    return Helper.getNonNull().hashCode();
  }

  // the null dereference is inside the library: located there, not reported
  int reachedLibraryOk() {
    return Helper.reached();
  }

  // the JDK's own Thread class is captured too; issues located in it are not the program's
  String threadOk() {
    return Thread.currentThread().getName();
  }
}
