/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The callees that give the earliest sites of deadlock_key.cpp their
// deadlocks. Nothing is reported here.

#include "deadlock_key.h"

namespace deadlock_key {

void Hooks::relock_in_peer() { std::lock_guard<std::mutex> guard(mu_); }

void Hooks::take_q_in_peer() { std::lock_guard<std::mutex> guard(q_); }

void relock_argument_in_peer(std::mutex& m) {
  std::lock_guard<std::mutex> guard(m);
}

} // namespace deadlock_key
