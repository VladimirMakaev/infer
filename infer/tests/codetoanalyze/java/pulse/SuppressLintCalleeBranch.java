/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.infer;

import com.facebook.infer.annotation.SuppressLint;

public class SuppressLintCalleeBranch {

  static int split(int x) {
    if (x > 0) {
      return 1;
    }
    return 0;
  }

  static int derefAfterTestBad(int x) {
    int r = split(x);
    Object p = null;
    return p.hashCode() + r;
  }

  // both branches of [split] reach the dereference, but its report here is suppressed: the error
  // stays latent so that callers still report it
  @SuppressLint("null-dereference")
  static int suppressedDerefAfterTest(int x) {
    int r = split(x);
    Object p = null;
    return p.hashCode() + r;
  }

  static int callSuppressedDerefAfterTestBad() {
    return suppressedDerefAfterTest(1);
  }
}
