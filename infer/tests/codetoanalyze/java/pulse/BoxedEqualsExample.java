/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.infer;

public class BoxedEqualsExample {

  // x.equals(null) is legal and returns false: the argument must not be dereferenced

  void booleanEqualsNullArgumentOk() {
    Boolean b = null;
    Boolean.TRUE.equals(b);
  }

  void integerEqualsNullArgumentOk() {
    Integer i = null;
    Integer.valueOf(42).equals(i);
  }

  static boolean isTrue(Boolean b) {
    return Boolean.TRUE.equals(b);
  }

  void callIsTrueWithNullOk() {
    isTrue(null);
  }

  static boolean isAnswer(Integer i) {
    return Integer.valueOf(42).equals(i);
  }

  void callIsAnswerWithNullOk() {
    isAnswer(null);
  }

  static Boolean trueOrNull(boolean c) {
    return c ? Boolean.TRUE : null;
  }

  boolean equalsNullableResultOk(boolean c) {
    return Boolean.TRUE.equals(trueOrNull(c));
  }

  boolean equalsItselfOk(Boolean b) {
    return b.equals(b);
  }

  // equals(null) returns false

  void booleanEqualsNullArgumentIsFalseOk() {
    Boolean b = null;
    Object o = null;
    if (Boolean.TRUE.equals(b)) {
      o.toString();
    }
  }

  void booleanEqualsNullArgumentIsFalseBad() {
    Boolean b = null;
    Object o = null;
    if (!Boolean.TRUE.equals(b)) {
      o.toString();
    }
  }

  void integerEqualsNullArgumentIsFalseBad() {
    Integer i = null;
    Object o = null;
    if (!Integer.valueOf(42).equals(i)) {
      o.toString();
    }
  }

  static void derefUnlessTrue(Boolean b, Object o) {
    if (!Boolean.TRUE.equals(b)) {
      o.toString();
    }
  }

  void callDerefUnlessTrueWithNullBad() {
    derefUnlessTrue(null, null);
  }

  void npeAfterIsTrueOfNullBad() {
    isTrue(null);
    Object o = null;
    o.toString();
  }

  // the argument may still be compared with null afterwards

  void nullCheckAfterEqualsBad(Boolean b) {
    Boolean.TRUE.equals(b);
    if (b == null) {
      Object o = null;
      o.toString();
    }
  }

  void unboxWhenNullAfterEqualsBad(Boolean b) {
    Boolean.TRUE.equals(b);
    if (b == null) {
      b.booleanValue();
    }
  }

  void unboxWhenNullBad(Boolean b) {
    if (b == null) {
      b.booleanValue();
    }
  }

  void nullCheckAfterIsTrueBad(Boolean b) {
    isTrue(b);
    if (b == null) {
      Object o = null;
      o.toString();
    }
  }

  void nullCheckAfterUnboxAndEqualsOk(Boolean b) {
    b.booleanValue();
    Boolean.TRUE.equals(b);
    if (b == null) {
      Object o = null;
      o.toString();
    }
  }

  void nullCheckAfterEqualsAndUnboxOk(Boolean b) {
    Boolean.TRUE.equals(b);
    b.booleanValue();
    if (b == null) {
      Object o = null;
      o.toString();
    }
  }

  static native Boolean unknownBoolean();

  void unknownNullCheckAfterEqualsAndUnboxOk() {
    Boolean b = unknownBoolean();
    Boolean.TRUE.equals(b);
    b.booleanValue();
    if (b == null) {
      Object o = null;
      o.toString();
    }
  }

  void nullCheckAfterTwoEqualsBad(Boolean b) {
    Boolean.TRUE.equals(b);
    Boolean.TRUE.equals(b);
    if (b == null) {
      Object o = null;
      o.toString();
    }
  }

  static boolean isTrueTwice(Boolean b) {
    Boolean.TRUE.equals(b);
    return Boolean.TRUE.equals(b);
  }

  void npeAfterIsTrueTwiceOfNullBad() {
    isTrueTwice(null);
    Object o = null;
    o.toString();
  }

  // a null receiver is still dereferenced

  void booleanEqualsNullReceiverBad() {
    Boolean b = null;
    b.equals(Boolean.TRUE);
  }

  void integerEqualsNullReceiverBad() {
    Integer i = null;
    i.equals(Integer.valueOf(42));
  }

  // equality of non-null values is unchanged

  void booleanEqualsSameValueBad() {
    Boolean a = new Boolean(true);
    Boolean b = new Boolean(true);
    Object o = null;
    if (a.equals(b)) {
      o.toString();
    }
  }

  void booleanEqualsSameValueOk() {
    Boolean a = new Boolean(true);
    Boolean b = new Boolean(true);
    Object o = null;
    if (!a.equals(b)) {
      o.toString();
    }
  }

  void booleanEqualsDifferentValueOk() {
    Boolean a = new Boolean(true);
    Boolean b = new Boolean(false);
    Object o = null;
    if (a.equals(b)) {
      o.toString();
    }
  }

  // the result stays tied to the argument's value, also through a callee

  void isAnswerOfFortyTwoOk() {
    Object o = null;
    if (!isAnswer(new Integer(42))) {
      o.toString();
    }
  }

  static void notTrueAndTrueLatent(Boolean left, Boolean right) {
    Object o = null;
    if (!isTrue(left) && isTrue(right)) {
      o.toString();
    }
  }

  void notTrueAndTrueOfSameValueOk(Boolean b) {
    notTrueAndTrueLatent(b, b);
  }

  static void derefIfEqualsTrueBad(Boolean b) {
    if (new Boolean(true).equals(b)) {
      Object o = null;
      o.toString();
    }
  }

  static void isTrueThenUnbox(Boolean b) {
    isTrue(b);
    b.booleanValue();
  }

  void isTrueThenUnboxWithNullBad() {
    isTrueThenUnbox(null);
  }

  // an argument already unboxed is not null

  static boolean isTrueAfterUse(Object o, Boolean b) {
    o.toString();
    return isTrue(b);
  }

  void unboxThenIsTrueAfterUseOk(Object o, Boolean b) {
    b.booleanValue();
    isTrueAfterUse(o, b);
  }

  void unboxThenIsTrueOk(Boolean b) {
    Object unused = null;
    b.booleanValue();
    isTrue(b);
  }

  void unboxThenIsTrueOfTrueOk(Boolean b) {
    b.booleanValue();
    if (b == Boolean.TRUE) {
      isTrue(b);
    }
  }

  // calls on unknown arguments add no paths, so none is dropped

  static boolean fiveCallsBad(boolean pass, Boolean a, Boolean b, Boolean c, Boolean d, Boolean e) {
    Object o = pass ? new Object() : null;
    boolean ra = Boolean.TRUE.equals(a);
    boolean rb = Boolean.TRUE.equals(b);
    boolean rc = Boolean.TRUE.equals(c);
    boolean rd = Boolean.TRUE.equals(d);
    boolean re = Boolean.TRUE.equals(e);
    o.toString();
    return ra | rb | rc | rd | re;
  }

  void branchOnIsTrueOfNullOk() {
    Object o = null;
    if (isTrue(null)) {
      o.toString();
    }
  }

  void branchOnIsTrueOfNullBad() {
    Object o = null;
    if (!isTrue(null)) {
      o.toString();
    }
  }

  // an argument of another class is never equal

  void otherClassOk() {
    if (new Boolean(true).equals(new Integer(1))) {
      Object o = null;
      o.toString();
    }
  }

  void otherClassAfterNullArgumentOk() {
    Boolean a = new Boolean(true);
    Boolean b = null;
    a.equals(b);
    if (a.equals(new Integer(1))) {
      Object o = null;
      o.toString();
    }
  }

  static void equalsNull() {
    Boolean b = null;
    new Boolean(true).equals(b);
  }

  void otherClassAfterCallOk() {
    equalsNull();
    if (new Boolean(true).equals(new Integer(1))) {
      Object o = null;
      o.toString();
    }
  }
}
