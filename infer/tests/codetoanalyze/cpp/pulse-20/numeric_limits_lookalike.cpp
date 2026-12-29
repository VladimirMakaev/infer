/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// a namespace std in an inline namespace of the program is not the standard
// library's, although it has the same qualified name
inline namespace vendor_abi {
namespace std {
template <class T>
struct numeric_limits {
  static constexpr T max() { return T(7); }
};
} // namespace std
} // namespace vendor_abi

namespace numeric_limits_lookalike {

int lookalike_max_ok() {
  int* p = nullptr;
  if (std::numeric_limits<int>::max() != 7) {
    return *p;
  }
  return 0;
}

} // namespace numeric_limits_lookalike
