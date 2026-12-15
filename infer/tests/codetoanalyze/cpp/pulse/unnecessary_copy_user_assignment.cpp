/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Copies that are reassigned through a copy assignment operator written by
// hand. The format of a FixedPoint is part of the object: its bit widths are
// const, so the implicit copy assignment is deleted, and the one written here
// converts the value into the destination's format instead of taking the
// source's. Code that iterates on such a value copies it once and then
// reassigns the copy; a reference would not do, since it cannot be reassigned
// and binding one to the source would write the source.

namespace user_assignment {

class FixedPoint {
 public:
  FixedPoint(long long raw, int int_bits, int frac_bits);
  FixedPoint(const FixedPoint& other)
      : int_bits_(other.int_bits_),
        frac_bits_(other.frac_bits_),
        raw_(other.raw_) {}
  FixedPoint& operator=(const FixedPoint& other) {
    raw_ = convert(other.raw_, other.frac_bits_, frac_bits_);
    return *this;
  }
  FixedPoint operator-(const FixedPoint& other) const;
  FixedPoint operator>>(unsigned int shift) const;
  long long raw() const { return raw_; }

 private:
  static long long convert(long long raw, int from_frac, int to_frac);
  const int int_bits_;
  const int frac_bits_;
  long long raw_;
};

int scale(unsigned int);

// Every iteration assigns both copies through the operator above, on paths the
// analysis explores, so the copies are modified and needed.
long long reassigned_through_user_assignment_ok(const FixedPoint& x,
                                                const FixedPoint& y,
                                                unsigned int iterations) {
  FixedPoint x_n = x;
  FixedPoint y_n = y;
  for (unsigned int j = 0; j < iterations; j++) {
    x_n = x_n - (y_n >> j);
    y_n = y_n - (x_n >> j);
  }
  return x_n.raw() + y_n.raw();
}

// The same reassignment where the analysis does not see it: with enough
// branching before the copy and two loops over the same unsigned bound, the
// paths that iterate the first loop are abandoned, and on the paths that
// survive the second loop -- the only code that writes the copy -- never runs.
// The operator taking the copy is not a const member, so the unexplored loop
// could have written it: stay silent.
long long reassigned_in_unexplored_loop_ok(const FixedPoint& x,
                                           unsigned int iterations,
                                           int a,
                                           int b,
                                           int c,
                                           int d,
                                           int e,
                                           int f) {
  long long acc = 0;
  if (a) {
    acc += 1;
  }
  if (b) {
    acc += 2;
  }
  if (c) {
    acc += 4;
  }
  if (d) {
    acc += 8;
  }
  if (e) {
    acc += 16;
  }
  if (f) {
    acc += 32;
  }
  for (unsigned int i = 0; i < iterations; i++) {
    acc += scale(i);
  }
  FixedPoint x_n = x;
  for (unsigned int j = 0; j < iterations; j++) {
    x_n = x_n >> j;
  }
  return x_n.raw() + acc;
}

// Control: the same type copied and then only read. A reference would do.
long long copy_only_read_bad(const FixedPoint& x) {
  FixedPoint x_n = x;
  return x_n.raw();
}

// Control: the same unexplored loop, but it only reads the copy through a const
// member. A region that can only read the copy cannot be hiding a modification,
// so the copy is still unnecessary.
long long read_only_in_unexplored_loop_bad(const FixedPoint& x,
                                           unsigned int iterations,
                                           int a,
                                           int b,
                                           int c,
                                           int d,
                                           int e,
                                           int f) {
  long long acc = 0;
  if (a) {
    acc += 1;
  }
  if (b) {
    acc += 2;
  }
  if (c) {
    acc += 4;
  }
  if (d) {
    acc += 8;
  }
  if (e) {
    acc += 16;
  }
  if (f) {
    acc += 32;
  }
  for (unsigned int i = 0; i < iterations; i++) {
    acc += scale(i);
  }
  FixedPoint x_n = x;
  for (unsigned int j = 0; j < iterations; j++) {
    acc += x_n.raw();
  }
  return acc;
}

} // namespace user_assignment
