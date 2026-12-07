/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "protected_cross_tu_votes.h"

namespace protected_cross_tu_votes {

void ByValueCopy::update(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  x += inspect_ok();
  value_ = x;
}

int ByValueCopy::inspect_ok() { return value_; }

void SharedReference::update(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  x += inspect_bad();
  value_ = x;
}

int SharedReference::inspect_bad() { return value_; }

void PublicRouteFirst::update(int x) {
  std::unique_lock<std::mutex> lock(mutex_);
  x += helper_bad();
  value_ = x;
}

int PublicRouteFirst::helper_bad() { return value_; }

int PublicRouteFirst::guarded_read_ok(std::unique_lock<std::mutex>& held) {
  return helper_bad();
}

void PrivateRouteFirst::update(int x) {
  std::unique_lock<std::mutex> lock(mutex_);
  x += helper_bad();
  value_ = x;
}

int PrivateRouteFirst::helper_bad() { return value_; }

int PrivateRouteFirst::guarded_read_ok(std::unique_lock<std::mutex>& held) {
  return helper_bad();
}

void SplitOwnership::update(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  x += inspect_ok(*this);
  value_ = x;
}

int SplitOwnership::inspect_ok(SplitOwnership& peer) { return value_ + peer.seed_; }

void CopiedView::update(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  x += inspect_bad();
  value_ = x;
}

int CopiedView::inspect_bad() { return value_; }

void GuardThroughReference::update(int x) {
  std::unique_lock<std::mutex> lock(mutex_);
  x += helper_bad();
  value_ = x;
}

int GuardThroughReference::helper_bad() { return value_; }

int GuardThroughReference::guarded_read_ok(std::unique_lock<std::mutex>& held) {
  return helper_bad();
}

int GuardThroughReference::read_other(GuardThroughReference& other) {
  std::unique_lock<std::mutex> empty;
  return other.guarded_read_ok(empty);
}

void EqualReadsLeftFirst::update_left(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  x += left_bad();
  value_ = x;
}

void EqualReadsLeftFirst::update_right(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  x += FN_right_bad();
  value_ = x;
}

int EqualReadsLeftFirst::left_bad() { return value_; }

int EqualReadsLeftFirst::FN_right_bad() { return value_; }

void EqualReadsRightFirst::update_left(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  x += FN_left_bad();
  value_ = x;
}

void EqualReadsRightFirst::update_right(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  x += right_bad();
  value_ = x;
}

int EqualReadsRightFirst::FN_left_bad() { return value_; }

int EqualReadsRightFirst::right_bad() { return value_; }

} // namespace protected_cross_tu_votes
