/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// No standard header here: `std` is a class of this program, and the end() of
// its nested `array` may return a different value each time.
struct std {
  struct array {
    int** current;
    int** end();
  };
};

int std_class_nested_array_end_bad(std::array& a) {
  auto* before = a.end();
  if (a.end() != before) {
    int* bad = nullptr;
    return *bad;
  }
  return 0;
}
