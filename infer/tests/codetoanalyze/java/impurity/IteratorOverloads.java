/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
import java.util.Enumeration;
import java.util.Iterator;

/*
 * A class implementing Iterator or Enumeration may also declare same-named methods with
 * parameters, or static ones. Calls to those are ordinary calls to the declared method.
 */
class IteratorOverloads {

  static class Segments implements Iterator<Object> {
    int position;

    public boolean hasNext() {
      return false;
    }

    // advances the iterator, as Iterator.next() does
    public Object next() {
      position++;
      return null;
    }

    public int next(float[] points, int offset) {
      return offset;
    }

    static Object next(Segments ignored) {
      return new Object();
    }
  }

  static class Names implements Iterator<String> {
    int position;

    public boolean hasNext() {
      return false;
    }

    // covariant return type: still the Iterator.next() signature; advances the iterator
    public String next() {
      position++;
      return "";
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

  int next_with_arguments_pure(Segments segments) {
    return segments.next(new float[8], 0);
  }

  Object next_element_with_argument_pure(Tokens tokens) {
    return tokens.nextElement(tokens);
  }

  // the calls without arguments are still the modelled Iterator.next(): the report names the
  // model's abstract iterator state (segments.*), not the body's write to segments.position
  Object next_impure(Segments segments) {
    return segments.next();
  }

  String covariant_next_impure(Names names) {
    return names.next();
  }

  // the static next(Segments) has as many call arguments as next(), but its body is pure
  Object static_next_with_one_argument_pure(Segments segments) {
    return Segments.next(segments);
  }
}
