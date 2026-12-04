/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// a translated definition of std::clamp is analysed like any other callee, and
// reading an uninitialized operand is reported
namespace std {
template <class T>
const T& clamp(const T& v, const T& lo, const T& hi) {
  return v < lo ? lo : hi < v ? hi : v;
}
} // namespace std

int clamp_uninitialized_value_bad() {
  int n;
  return std::clamp(n, 0, 10);
}

int clamp_uninitialized_bound_bad() {
  int n;
  return std::clamp(5, 0, n);
}

int clamp_defined_initialized_ok(int n) { return std::clamp(n, 0, 10); }
