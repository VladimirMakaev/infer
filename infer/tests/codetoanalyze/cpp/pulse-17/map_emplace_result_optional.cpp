/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <map>
#include <optional>

namespace map_emplace_result_optional {

// the model of std::optional keeps the value behind a field of its own, which
// the element of the map must not share with the original
int source_reset_ok() {
  std::map<int, std::optional<int>> map;
  std::optional<int> value = 3;
  auto inserted = map.emplace(1, value);
  value.reset();
  return inserted.first->second.value();
}

int empty_value_bad() {
  std::optional<int> value;
  return value.value();
}

} // namespace map_emplace_result_optional
