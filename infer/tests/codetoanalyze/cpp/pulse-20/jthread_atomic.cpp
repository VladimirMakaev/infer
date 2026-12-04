/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <atomic>
#include <thread>

namespace jthread_atomic {

// The destructor of std::jthread joins the thread, which may have changed the
// atomics its callable writes.
void destroyed_then_load_bad() {
  std::atomic<int> state{0};
  state.store(1);
  {
    std::jthread writer([&state] { state.store(2); });
  }
  if (state.load() == 2) {
    int* p = nullptr;
    *p = 1;
  }
}

void not_captured_ok() {
  std::atomic<int> state{0};
  state.store(1);
  { std::jthread other([] {}); }
  if (state.load() != 1) {
    int* p = nullptr;
    *p = 1;
  }
}

} // namespace jthread_atomic
