/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <variant>

struct ThrowingAlternative {
  ThrowingAlternative(); // may throw
};

using Variant = std::variant<int, ThrowingAlternative>;

// v.emplace<1>() throwing leaves v valueless, and its caller may pass it on:
// index() is variant_npos then
int variant_valueless_input_Bad(const Variant& v) {
  if (v.index() == std::variant_npos) {
    int a[2] = {};
    return a[4];
  }
  return 0;
}

int variant_alternative_input_Bad(const Variant& v) {
  if (v.index() == 0) {
    int a[2] = {};
    return a[4];
  }
  return 0;
}
