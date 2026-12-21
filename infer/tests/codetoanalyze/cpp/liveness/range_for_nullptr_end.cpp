/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>

// A range whose end() returns a sentinel of another type than begin(). The
// range-for loop stores end() in a compiler-generated variable and compares the
// cursor with it on every iteration.

namespace range_for_nullptr_end {

struct Cursor {
  int* p;
  int& operator*() const { return *p; }
  Cursor& operator++() {
    ++p;
    return *this;
  }
  bool operator!=(std::nullptr_t) const { return *p != 0; }
  bool operator!=(const int* end) const { return p != end; }
};

// Iterates up to a zero element.
struct Terminated {
  int* data;
  Cursor begin() const { return {data}; }
  std::nullptr_t end() const { return nullptr; }
};

// Iterates up to a pointer.
struct Bounded {
  int* data;
  int* last;
  Cursor begin() const { return {data}; }
  const int* end() const { return last; }
};

// KNOWN LIMITATION: operator!=(std::nullptr_t) gets the end variable through an
// implicit NullToPointer cast of type std::nullptr_t, translated as a null
// constant that drops its operand, so the loop's read of it is not seen.
int FP_nullptr_end_range_for_ok(const Terminated& t) {
  int s = 0;
  for (int v : t) {
    s += v;
  }
  return s;
}

// The same loop with a pointer sentinel: the read of the end variable is seen.
int pointer_end_range_for_ok(const Bounded& b) {
  int s = 0;
  for (int v : b) {
    s += v;
  }
  return s;
}

// TRUE POSITIVE: overwritten before any read.
int dead_store_bad(int a) {
  int x = a + 1;
  x = a - 1;
  return x;
}

} // namespace range_for_nullptr_end
