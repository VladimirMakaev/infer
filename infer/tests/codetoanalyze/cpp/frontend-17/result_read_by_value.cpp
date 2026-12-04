/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>

struct Ints {
  int& operator[](int i);
  int& first();
  long& total();
  bool& flag();
  volatile int& sample();
};

enum class Level { Low, High };

const int& pick(const int& a, const int& b);

// the calls returning a reference to an integer that is only read get the
// read_by_value flag; the call passed by reference to [pick] does not
int read_by_value(const int& a, const int& lo, const int& hi, Ints& ints) {
  int x = std::clamp(a, lo, hi);
  int y = ints[1];
  int z = (ints.first());
  long t = ints.total();
  int w = pick(ints[2], hi);
  return x + y + z + static_cast<int>(t) + w;
}

// the returned reference is kept, its address taken or written through, or the
// type is not a non-volatile builtin integer
int not_read_by_value(
    const int& a, const int& lo, const int& hi, Ints& ints, double d) {
  const int& r = std::clamp(a, lo, hi);
  const int* p = &std::clamp(a, lo, hi);
  Level l = std::clamp(Level::Low, Level::Low, Level::High);
  double e = std::clamp(d, 0.0, 1.0);
  bool b = ints.flag();
  ints.first() = 3;
  int& q = ints[0];
  int s = ints.sample();
  return r + *p + q + static_cast<int>(e) + (l == Level::Low) + b + s;
}
