/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// See private_peer.h. Nothing is reported here.

#include <mutex>

#include "private_peer.h"

std::mutex gate_a;
std::mutex gate_b;

void Gate::ab() { ab_locked(); }

void Gate::ab_locked() {
  std::lock_guard<std::mutex> a(gate_a);
  std::lock_guard<std::mutex> b(gate_b);
}

void Gate::ba_locked() {
  std::lock_guard<std::mutex> b(gate_b);
  std::lock_guard<std::mutex> a(gate_a);
}
