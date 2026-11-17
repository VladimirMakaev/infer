/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <vector>

namespace autofix_position {

struct Vec {
  std::vector<int> vec;
  const std::vector<int>& get_const_ref() const { return vec; }
};

// reported with the edit that binds a reference instead
void valid_location_copy_bad(const Vec& v) { auto x = v.get_const_ref(); }

void reference_binding_ok(const Vec& v) { auto& x = v.get_const_ref(); }

// As in preprocessed or generated input, the line directive moves the copy onto line 28, the
// closing brace, so its column is past the end of the line read back: the copy is reported
// without an edit. Keep this function last, and the directive equal to the brace's line.
void remapped_location_copy_bad(const Vec& v) {
#line 28
  auto x = v.get_const_ref();
}

} // namespace autofix_position
