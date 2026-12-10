/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.infer;

import java.util.Enumeration;
import java.util.Iterator;

/**
 * A class implementing {@link Iterator} or {@link Enumeration} may also declare same-named methods
 * with parameters, or static ones. Calls to those are ordinary calls, not calls to the modelled
 * interface method.
 */
class IteratorOverloads {

  static class Segments implements Iterator<Object> {
    public boolean hasNext() {
      return false;
    }

    public Object next() {
      return null;
    }

    public int next(float[] points, int offset) {
      return offset;
    }

    public Object next(Object fallback) {
      return fallback;
    }
  }

  static class Tokens implements Enumeration<Object> {
    public boolean hasMoreElements() {
      return false;
    }

    public Object nextElement() {
      return null;
    }

    public Object nextElement(Object fallback) {
      return fallback;
    }
  }

  // a static method taking one argument has the same number of call arguments as next()
  static class Cursor implements Iterator<Object> {
    public boolean hasNext() {
      return false;
    }

    public Object next() {
      return null;
    }

    static Object next(Cursor ignored) {
      return new Object();
    }
  }

  static class Elements implements Enumeration<Object> {
    public boolean hasMoreElements() {
      return false;
    }

    public Object nextElement() {
      return null;
    }

    static Object nextElement(Elements ignored) {
      return null;
    }
  }

  int nextWithArgumentsOk(Segments segments) {
    float[] points = new float[8];
    return segments.next(points, 0);
  }

  void nextOverloadReturnsArgumentOk(Segments segments) {
    segments.next(new Object()).toString();
  }

  void nextOverloadReturnsNullBad(Segments segments) {
    segments.next(null).toString();
  }

  void nextElementOverloadReturnsArgumentOk(Tokens tokens) {
    tokens.nextElement(new Object()).toString();
  }

  void nextElementOverloadReturnsNullBad(Tokens tokens) {
    tokens.nextElement(null).toString();
  }

  void staticNextWithOneArgumentOk() {
    Cursor.next(null).toString();
  }

  void staticNextElementReturnsNullBad(Elements elements) {
    Elements.nextElement(elements).toString();
  }

  // Stands for a library class whose bytecode is on the classpath but not captured: its static
  // next(LibraryCursor cursor) returns cursor.next(). Declared native here, so that, as for a
  // library method, the analysis sees no body.
  static class LibraryCursor implements Iterator<Object> {
    public boolean hasNext() {
      return false;
    }

    public Object next() {
      return new Object();
    }

    static native Object next(LibraryCursor cursor);
  }

  // FN: the library implementation dereferences its argument, but a static next(...) with no body
  // is an unknown call, so nothing is reported. The Iterator.next() model is not applied to it,
  // since it is not the argument-less instance method.
  void FN_staticNextOfLibraryIteratorWithNullBad() {
    LibraryCursor.next(null);
  }
}
