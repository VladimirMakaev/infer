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
  FN_set_locked_bad(x);
}

void SameClass::FN_set_locked_bad(int x) {
  last_ = x_;
  x_ = x;
}

void ChainedSameClass::set(int x) {
  std::lock_guard<std::mutex> lock(mutex_);
  FN_outer_bad(x);
}

void ChainedSameClass::FN_outer_bad(int x) { FN_inner_bad(x); }

void ChainedSameClass::FN_inner_bad(int x) {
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

} // namespace protected_cross_tu
