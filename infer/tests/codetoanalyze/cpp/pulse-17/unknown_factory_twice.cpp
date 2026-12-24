/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace unknown_factory_twice {

struct Shape {
  virtual ~Shape() = default;
  virtual Shape* clone() const = 0;
  int area = 0;
};

// The only implementation of Shape: clone() returns a new copy on each call.
struct Square final : Shape {
  Shape* clone() const override { return new Square(*this); }
};

// Calling clone() through a Shape& is a call without a summary. Two such calls
// with the same arguments are given one result, so deleting the two new copies
// reads as deleting one object twice.
void FP_clone_twice_delete_both_ok(const Square& square) {
  const Shape& s = square;
  Shape* p = s.clone();
  Shape* q = s.clone();
  delete p;
  delete q;
}

// get() returns the same object on each call, so it really is deleted twice
struct Holder {
  Shape* get() const { return shape; }
  Shape* shape;
};

void get_twice_delete_both_bad(const Holder& holder) {
  Shape* p = holder.get();
  Shape* q = holder.get();
  delete p;
  delete q;
}

} // namespace unknown_factory_twice
