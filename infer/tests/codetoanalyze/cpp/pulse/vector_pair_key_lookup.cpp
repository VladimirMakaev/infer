/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <string>
#include <utility>
#include <vector>

// Known false positive. A linear search over a vector of key/value pairs finds
// a key that the vector's initializer list put there, yet Pulse keeps the
// search's "not found" path and reports the null it returns. The checked
// lookup is silent; searches that really return null (an empty vector, a key
// the initializer did not add) must keep reporting.

namespace vector_pair_key_lookup {

using Map = std::vector<std::pair<std::string, int>>;

int* find(Map& m, const std::string& key) {
  for (auto& [k, val] : m) {
    if (k == key) {
      return &val;
    }
  }
  return nullptr;
}

int FP_key_from_initializer_ok() {
  Map m{{"imports", 1}};
  return *find(m, "imports");
}

int checked_lookup_ok() {
  Map m{{"imports", 1}};
  int* p = find(m, "imports");
  return p ? *p : 0;
}

int empty_map_bad() {
  Map m;
  return *find(m, "imports");
}

int other_key_bad() {
  Map m{{"defs", 1}};
  return *find(m, "imports");
}

} // namespace vector_pair_key_lookup
