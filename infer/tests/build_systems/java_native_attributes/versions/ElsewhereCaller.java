/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.infer;

// Compiled against versions/elsewhere, so its capture knows Reversed.read() from the classpath.
class ElsewhereCaller {
  String call() {
    return Reversed.read();
  }
}
