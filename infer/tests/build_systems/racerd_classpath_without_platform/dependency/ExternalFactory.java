/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.racerdclasspathwithoutplatform;

import java.util.HashSet;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;

// compiled onto the classpath only, never captured: a library class whose static newKeySet
// overload returns a plain set
public class ExternalFactory extends ConcurrentHashMap<String, String> {
  public static Set<String> newKeySet(String ignored) {
    return new HashSet<>();
  }
}
