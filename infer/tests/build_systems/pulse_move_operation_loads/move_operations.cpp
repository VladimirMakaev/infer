/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <utility>

// A class with move operations that move, so that an unnecessary copy of it gets the advice to
// use std::move, and with methods that are neither: deciding whether the copy's move operation
// copies must not have to look at them.
struct Movable {
  int* data;
  Movable() : data(nullptr) {}
  Movable(const Movable& other) : data(other.data) {}
  Movable(Movable&& other) : data(other.data) { other.data = nullptr; }
  Movable& operator=(const Movable& other) {
    data = other.data;
    return *this;
  }
  Movable& operator=(Movable&& other) {
    data = other.data;
    other.data = nullptr;
    return *this;
  }
  int size() const;
  int capacity() const;
  void clear();
  Movable& append(int);
};

void take_by_value(Movable m);

void copy_into_parameter_bad() {
  Movable source;
  take_by_value(source);
}

void copy_assignment_bad() {
  Movable source;
  Movable target;
  target = source;
}
