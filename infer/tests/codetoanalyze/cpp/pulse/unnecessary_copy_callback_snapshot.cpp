/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Known false positive. A member container of callbacks is copied before the
// callbacks run, because a callback may register or unregister one and so
// change the member while the loop walks it. The callbacks are opaque calls
// that do not receive the owner, so the copy is taken as unmodified and a const
// reference is advised, which the callbacks could invalidate. The FP_ row
// disappears when an opaque call made while the copy is live counts as a
// possible change of a source reachable from `this`; the _bad control, a copy
// that is only read with no call while it is live, must keep reporting.

#include <functional>
#include <vector>

namespace unnecessary_copy_callback_snapshot {

struct Observers {
  std::vector<std::function<void()>> listeners;

  void FP_notify_from_snapshot_ok() {
    const std::vector<std::function<void()>> snapshot = listeners;
    for (const auto& listener : snapshot) {
      listener();
    }
  }

  void notify_from_snapshot_after_clear_ok() {
    std::vector<std::function<void()>> snapshot = listeners;
    listeners.clear();
    for (const auto& listener : snapshot) {
      listener();
    }
  }

  size_t count_from_copy_bad() {
    const std::vector<std::function<void()>> snapshot = listeners;
    return snapshot.size();
  }
};

} // namespace unnecessary_copy_callback_snapshot
