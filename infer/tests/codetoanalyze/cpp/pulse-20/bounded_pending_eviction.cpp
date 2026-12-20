/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <array>
#include <cstddef>

namespace bounded_pending_eviction {

struct Entry {
  bool in_use;
  bool pending;
  unsigned last_used;
  int value;
};

// Only caller: bounded_pending_ok, which keeps at most 32 of the 64 entries
// pending, so the loop always finds a least recent entry.
// FP: the caller's bound on pending entries does not reach the eviction loop
static void FP_evict_bounded_ok(std::array<Entry, 64>& entries) {
  Entry* free_slot = nullptr;
  Entry* least_recent = nullptr;
  for (auto& entry : entries) {
    if (!entry.in_use) {
      if (free_slot == nullptr) {
        free_slot = &entry;
      }
    } else if (!entry.pending && (least_recent == nullptr ||
                                  entry.last_used < least_recent->last_used)) {
      least_recent = &entry;
    }
  }
  if (free_slot != nullptr) {
    *free_slot = Entry{true, false, 0, 1};
    return;
  }
  *least_recent = Entry{true, false, 0, 2};
}

// Only caller: all_pending, which makes every entry pending, so the loop finds
// no least recent entry.
static void evict_all_pending_bad(std::array<Entry, 64>& entries) {
  Entry* free_slot = nullptr;
  Entry* least_recent = nullptr;
  for (auto& entry : entries) {
    if (!entry.in_use) {
      if (free_slot == nullptr) {
        free_slot = &entry;
      }
    } else if (!entry.pending && (least_recent == nullptr ||
                                  entry.last_used < least_recent->last_used)) {
      least_recent = &entry;
    }
  }
  if (free_slot != nullptr) {
    *free_slot = Entry{true, false, 0, 1};
    return;
  }
  *least_recent = Entry{true, false, 0, 2};
}

void bounded_pending_ok(const std::array<bool, 64>& pending,
                        const std::array<unsigned, 64>& seen) {
  std::array<Entry, 64> entries{};
  unsigned count = 0;
  for (std::size_t i = 0; i < entries.size(); ++i) {
    const bool is_pending = count < 32 && pending[i];
    entries[i] = Entry{true, is_pending, seen[i], 0};
    count += is_pending;
  }
  FP_evict_bounded_ok(entries);
}

// The null is reported in its helper, evict_all_pending_bad.
void all_pending() {
  std::array<Entry, 64> entries{};
  for (auto& entry : entries) {
    entry = Entry{true, true, 0, 0};
  }
  evict_all_pending_bad(entries);
}

} // namespace bounded_pending_eviction
