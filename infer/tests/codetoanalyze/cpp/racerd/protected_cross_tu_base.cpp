/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "protected_cross_tu.h"

namespace protected_cross_tu {

void Base::set(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  set_locked_bad(x);
}

void Base::set_locked_bad(int x) {
  last_ = x_;
  x_ = x;
}

void SafeBase::set(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  set_locked_ok(x);
}

void SafeBase::set_locked_ok(int x) {
  last_ = x_;
  x_ = x;
}

void SameClass::set(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  set_locked_bad(x);
}

void SameClass::set_locked_bad(int x) {
  last_ = x_;
  x_ = x;
}

void ChainedSameClass::set(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  outer_bad(x);
}

void ChainedSameClass::outer_bad(int x) { inner_bad(x); }

void ChainedSameClass::inner_bad(int x) {
  last_ = x_;
  x_ = x;
}

void CreditedCrossTu::set(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  helper_ok(x);
}

void CreditedCrossTu::set_via_middle(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  middle_ok(x);
}

void CreditedCrossTu::helper_ok(int x) {
  last_ = x_;
  x_ = x;
}

void DeepCreditedCrossTu::set(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  helper_ok(x);
}

void DeepCreditedCrossTu::set_via_outer(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  outer_ok(x);
}

void DeepCreditedCrossTu::helper_ok(int x) {
  last_ = x_;
  x_ = x;
}

void CreditedOnlyCrossTu::set(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  middle_ok(x);
}

void CreditedOnlyCrossTu::FP_helper_ok(int x) {
  last_ = x_;
  x_ = x;
}

void ClosedOwner::exercise(int x) {
  ClosedOwner local;
  local.set(x);
  local.poke(x);
}

void ClosedOwner::set(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  set_locked_ok(x);
}

void ClosedOwner::set_locked_ok(int x) {
  last_ = x_;
  x_ = x;
}

void OpenOwner::set(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  set_locked_bad(x);
}

void OpenOwner::set_locked_bad(int x) {
  last_ = x_;
  x_ = x;
}

EscapingOwner& EscapingOwner::shared() {
  static EscapingOwner owner;
  return owner;
}

void EscapingOwner::set(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  set_locked_bad(x);
}

void EscapingOwner::set_locked_bad(int x) {
  last_ = x_;
  x_ = x;
}

void PublishedOwner::exercise(int x) {
  PublishedOwner local;
  publish(&local);
  local.set(x);
}

void PublishedOwner::set(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  set_locked_bad(x);
}

void PublishedOwner::set_locked_bad(int x) {
  last_ = x_;
  x_ = x;
}

StoredOwner* last_stored_owner = nullptr;

void StoredOwner::exercise(int x) {
  last_stored_owner = new StoredOwner();
  last_stored_owner->set(x);
}

void StoredOwner::set(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  set_locked_bad(x);
}

void StoredOwner::set_locked_bad(int x) {
  last_ = x_;
  x_ = x;
}

OwnerRegistry owner_registry;

void RegisteredOwner::exercise(int x) {
  owner_registry.owner = new RegisteredOwner();
  owner_registry.owner->set(x);
}

void RegisteredOwner::set(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  set_locked_bad(x);
}

void RegisteredOwner::set_locked_bad(int x) {
  last_ = x_;
  x_ = x;
}

void CapturedOwner::exercise(int x) {
  CapturedOwner local;
  run_later([&local, x] { local.poke(x); });
  local.set(x);
}

void CapturedOwner::set(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  set_locked_bad(x);
}

void CapturedOwner::set_locked_bad(int x) {
  last_ = x_;
  x_ = x;
}

BefriendedOwner* make_befriended_owner() { return new BefriendedOwner(); }

void BefriendedOwner::set(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  set_locked_bad(x);
}

void BefriendedOwner::set_locked_bad(int x) {
  last_ = x_;
  x_ = x;
}

} // namespace protected_cross_tu
