/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
import java.util.AbstractList;
import java.util.Iterator;

/*
 * A class implementing a modelled interface may also declare same-named methods with parameters,
 * or static ones. Calls to those are ordinary calls, analyzed like any other method.
 */
class ModelOverloads {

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
  }

  static class Bag extends AbstractList<Object> {
    public Object get(int index) {
      return null;
    }

    public int size() {
      return 0;
    }

    public int size(int bucket) {
      return bucket;
    }

    // as many call arguments as size()
    static int size(Bag ignored) {
      return 3;
    }
  }

  void next_with_arguments_ok(Segments segments) {
    int[] a = new int[4];
    a[segments.next(new float[8], 3)] = 0;
  }

  void next_with_arguments_bad(Segments segments) {
    int[] a = new int[4];
    a[segments.next(new float[8], 4)] = 0;
  }

  void size_with_argument_ok(Bag bag) {
    int[] a = new int[4];
    a[bag.size(3)] = 0;
  }

  void size_with_argument_bad(Bag bag) {
    int[] a = new int[4];
    a[bag.size(4)] = 0;
  }

  void static_size_with_one_argument_ok(Bag bag) {
    int[] a = new int[4];
    a[Bag.size(bag)] = 0;
  }

  void static_size_with_one_argument_bad(Bag bag) {
    int[] a = new int[4];
    a[Bag.size(bag) + 1] = 0;
  }
}
