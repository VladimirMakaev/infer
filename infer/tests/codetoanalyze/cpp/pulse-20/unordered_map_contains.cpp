/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <unordered_map>

namespace unordered_map_contains {

int contains_registered_ok() {
  std::unordered_map<int, int*> registry;
  registry[1] = nullptr;
  if (!registry.contains(1)) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int contains_missing_bad() {
  std::unordered_map<int, int*> registry;
  registry[1] = nullptr;
  if (!registry.contains(2)) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

} // namespace unordered_map_contains
