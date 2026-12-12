/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A class of the program with the name of a kotlin-stdlib class (kotlinc needs
// -Xallow-kotlin-package for it): Infer must capture this one, not the library's.
package kotlin.text

import java.io.FileOutputStream

class Typography {
  fun shadowLeakBad(path: String) {
    val out = FileOutputStream(path)
    out.write(1)
  }
}
