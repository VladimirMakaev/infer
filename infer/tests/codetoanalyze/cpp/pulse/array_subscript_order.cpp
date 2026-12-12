/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <iterator>

// Distinct constant subscripts of a local array are distinct, ordered addresses,
// whether or not the elements have been written.
namespace array_subscript_order {

int distance_of_constant_subscripts_ok() {
  int buf[4];
  int* first = &buf[0];
  int* last = &buf[3];
  if (std::distance(first, last) == 0) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int subtraction_of_constant_subscripts_ok() {
  int buf[4];
  int* first = &buf[0];
  int* last = &buf[3];
  if (last - first == 0) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int distance_is_positive_ok() {
  int buf[4] = {1, 2, 3, 4};
  int* first = &buf[0];
  int* last = &buf[3];
  if (std::distance(first, last) <= 0) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int last_subscript_taken_first_ok() {
  int buf[4];
  int* last = &buf[3];
  int* first = &buf[0];
  if (std::distance(first, last) <= 0) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

struct Counter {
  int count;
  Counter() : count(0) {}
};

int distance_of_class_elements_ok() {
  Counter buf[4];
  Counter* first = &buf[0];
  Counter* last = &buf[3];
  if (std::distance(first, last) == 0) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int empty_range_bad() {
  int buf[4];
  int* first = &buf[2];
  int* last = &buf[2];
  if (std::distance(first, last) == 0) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int reversed_range_bad() {
  int buf[4];
  int* first = &buf[3];
  int* last = &buf[0];
  if (std::distance(first, last) < 0) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// the subscripts are ordered, not given exact distances: an offset computed by
// arithmetic can still reach another subscript's element
int offset_reaching_a_subscript(int k) {
  int buf[4] = {1, 2, 3, 4};
  if (k < 0 || k > 3) {
    return 0;
  }
  int* q = &buf[0] + k;
  *q = 9;
  if (k == 3) {
    return *static_cast<int*>(nullptr);
  }
  return buf[3];
}

int offset_reaching_a_subscript_bad() { return offset_reaching_a_subscript(3); }

// only subscripts against element 0 are ordered
int FP_distance_between_nonzero_subscripts_ok() {
  int buf[4];
  int* first = &buf[1];
  int* last = &buf[3];
  if (std::distance(first, last) == 0) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

} // namespace array_subscript_order
