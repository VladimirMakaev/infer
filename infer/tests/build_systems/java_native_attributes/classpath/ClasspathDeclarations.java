/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.infer;

// Compiled but never captured: its methods are only ever known from the classpath.
public abstract class ClasspathDeclarations {
  public abstract void abstractOnClasspathOk();

  public native void nativeOnClasspathOk();
}
