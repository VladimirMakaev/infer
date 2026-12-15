/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package helper;

// A library next to a jar named rt.jar that is not a Java runtime. Only a whole-class capture
// translates Empty.area(): no call names it, it is reached through the dynamic type.
public class Shapes {
  public Object area() {
    return new Object();
  }

  public static Shapes empty() {
    return new Empty();
  }

  static class Empty extends Shapes {
    @Override
    public Object area() {
      return null;
    }
  }
}
