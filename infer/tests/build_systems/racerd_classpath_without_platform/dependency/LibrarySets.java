/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.racerdclasspathwithoutplatform;

import java.util.HashSet;
import java.util.Set;

// compiled onto the classpath only, never captured: a library class with a static newKeySet that
// has the JDK's signature but returns a plain set
public class LibrarySets {
  public static Set<String> newKeySet(int capacity) {
    return new HashSet<>(capacity);
  }
}
