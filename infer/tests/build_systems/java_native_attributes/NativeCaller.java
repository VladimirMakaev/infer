/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.infer;

// Captured as a separate target, with NativeMethods and ClasspathDeclarations only on its
// classpath, so the capture of this file knows their methods from the classpath alone.
public class NativeCaller {
  public void callOk(NativeMethods methods, ClasspathDeclarations declarations) {
    methods.nativeInstanceBad();
    NativeMethods.nativeStaticBad();
    methods.nativeOverloadBad(1);
    methods.abstractOk();
    methods.ordinaryOk();
    declarations.abstractOnClasspathOk();
    declarations.nativeOnClasspathOk();
  }

  public void nullCallerBad() {
    Object value = null;
    value.toString();
  }
}
