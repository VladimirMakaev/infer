/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <memory>
#include <span>
#include <utility>
#include <vector>

// Known false positive. `knows_all(keys)` holds only if every key of the span
// is in the registry, and the registry does not change afterwards, so the
// lookups of the same keys cannot fail. Pulse does not carry the range-wide
// fact into the per-key lookups and reports their null result. A single
// checked lookup is silent; lookups with no check at all are the control.

namespace checked_span_lookup {

struct Manager {
  int value;
};

class Owner {
 public:
  int FP_lookups_after_knows_all_ok(std::span<const int> keys) const {
    if (!knows_all(keys)) {
      return 0;
    }
    int sum = 0;
    for (int k : keys) {
      sum += lookup(k)->value;
    }
    return sum;
  }

  int checked_lookup_ok(int k) const {
    const Manager* m = lookup(k);
    return m ? m->value : 0;
  }

  int unchecked_lookups_bad(std::span<const int> keys) const {
    int sum = 0;
    for (int k : keys) {
      sum += lookup(k)->value;
    }
    return sum;
  }

 private:
  const Manager* lookup(int k) const {
    auto it = std::ranges::find_if(
        managers_, [k](const auto& entry) { return entry.first == k; });
    return it == managers_.end() ? nullptr : it->second.get();
  }

  bool knows_all(std::span<const int> keys) const {
    return std::ranges::all_of(keys,
                               [this](int k) { return lookup(k) != nullptr; });
  }

  std::vector<std::pair<int, std::shared_ptr<Manager>>> managers_;
};

} // namespace checked_span_lookup
