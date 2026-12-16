/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdint>

namespace entry_objects_vs_later_storage {

// Compares two addresses as integers out of sight of the callers in
// entry_objects_vs_later_storage.cpp, which see only its summary.
bool same_bits(std::uintptr_t a, std::uintptr_t b) {
  if (a == b) {
    return true;
  }
  return false;
}

} // namespace entry_objects_vs_later_storage
