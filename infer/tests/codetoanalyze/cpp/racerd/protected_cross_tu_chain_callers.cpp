/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "protected_cross_tu_chain.h"

namespace protected_cross_tu_chain {

// Unlocked: public, then protected, then the helper.
void ProtectedChainUnlocked::set_unlocked(int x) { middle(x); }

void ProtectedChainUnlocked::middle(int x) { FN_helper_bad(x); }

// Unlocked: public, then private, then the helper.
void PrivateChainUnlocked::set_unlocked(int x) { via(x); }

void PrivateChainUnlocked::via(int x) { FN_helper_bad(x); }

// Its only caller, in the other file, holds the lock.
void ProtectedChainLocked::middle(int x) { helper_ok(x); }

void PhantomLocked::poll(int x) {
  {
    std::unique_lock<std::mutex> lock(mutex_);
    wait_like(lock);
  }
  FN_helper_bad(x);
}

void Derived::set_unlocked(int x) { helper_bad(x); }

} // namespace protected_cross_tu_chain
