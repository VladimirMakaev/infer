/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The return value is stored before the destructors of the locals run; the
// store becomes the ret terminator of the block that flows into the exit, and
// the value returned is the one saved before a destructor changes the variable.
// Exceptional exits keep no edge to the SIL exceptions sink.

struct Guard {
  int* p;
  ~Guard() {}
};

struct Bump {
  int* p;
  ~Bump() { *p = 7; }
};

int read_with_guard(int* p) {
  Guard g{p};
  return *p;
}

void touch_with_guard(int* p) {
  Guard g{p};
  *p = 0;
}

int saved_before_bump(int x) {
  Bump b{&x};
  return x;
}

int throw_or_return(int* p) {
  Guard g{p};
  if (p == nullptr) {
    throw 1;
  }
  return *p;
}
