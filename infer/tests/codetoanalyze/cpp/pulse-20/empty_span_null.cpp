/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <span>

namespace empty_span_null {

// The data of a subspan is the span's data plus an offset, but nothing has checked the span's data
// itself: an empty span over a null pointer is valid, and so is its empty subspan, whose data is
// still null. Testing that pointer after reading through it is not the dead branch it would be for
// the address of an element of an object known to be valid.
int read_subspan(int* storage, std::size_t offset) {
  auto sub = std::span<int>(storage, std::size_t{0}).subspan(offset, 0);
  int* ptr = sub.data();
  int value = *ptr;
  return ptr ? value : 0;
}

int empty_subspan_bad() { return read_subspan(nullptr, 0); }

// the same, with a null constant on the path of the access so that the report is not suppressed
int read_shifted_subspan(int* storage, std::size_t offset) {
  std::size_t zero = 0;
  auto sub = std::span<int>(storage + zero, std::size_t{0}).subspan(offset, 0);
  int* ptr = sub.data();
  int value = *ptr;
  return ptr ? value : 0;
}

int shifted_empty_subspan_bad() { return read_shifted_subspan(nullptr, 0); }

// at offset zero the element is the span's data itself: reading through it is the only thing that
// requires it valid, which cannot also prove it is not null
int read_front(std::span<int> s) {
  int* ptr = s.subspan(0, 0).data();
  int value = *ptr;
  return ptr ? value : 0;
}

int null_span_front_bad() {
  int* storage = nullptr;
  return read_front(std::span<int>(storage, std::size_t{0}));
}

} // namespace empty_span_null
