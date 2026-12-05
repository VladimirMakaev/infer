/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <string_view>

// The model of std::string_view keeps the length in a field of its own, which holds the value
// itself. The lengths of two different local views can be equal: applying a summary that needs
// them equal is not refused, unlike making the fields of two different locals one cell.

namespace string_view_equal_lengths {

static bool same_size(const std::string_view& a, const std::string_view& b) {
  if (a.size() == b.size()) {
    return true;
  }
  return false;
}

int equal_unknown_lengths_bad(std::size_t n, std::size_t m) {
  std::string_view a("abc", n & 3), b("xyz", m & 3);
  if (same_size(a, b)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int equal_known_lengths_bad() {
  std::string_view a("abc", 2), b("xyz", 2);
  if (same_size(a, b)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int unequal_known_lengths_ok() {
  std::string_view a("abc", 2), b("xyz", 3);
  if (same_size(a, b)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

} // namespace string_view_equal_lengths
