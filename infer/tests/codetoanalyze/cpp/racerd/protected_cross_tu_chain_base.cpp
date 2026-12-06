/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "protected_cross_tu_chain.h"

namespace protected_cross_tu_chain {

void ProtectedChainUnlocked::set(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  FN_helper_bad(x);
}

void ProtectedChainUnlocked::FN_helper_bad(int x) {
  last_ = x_;
  x_ = x;
}

void PrivateChainUnlocked::set(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  FN_helper_bad(x);
}

void PrivateChainUnlocked::FN_helper_bad(int x) {
  last_ = x_;
  x_ = x;
}

void ProtectedChainLocked::set(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  helper_ok(x);
}

void ProtectedChainLocked::set_via_middle(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  middle(x);
}

void ProtectedChainLocked::helper_ok(int x) {
  last_ = x_;
  x_ = x;
}

void PhantomLocked::set(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  FN_helper_bad(x);
}

void PhantomLocked::FN_helper_bad(int x) {
  last_ = x_;
  x_ = x;
}

void DerivedBase::set(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  helper_bad(x);
}

void DerivedBase::helper_bad(int x) {
  last_ = x_;
  x_ = x;
}

} // namespace protected_cross_tu_chain
