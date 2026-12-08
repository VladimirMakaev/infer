/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "target.h"

void Target::write(int value) {
  std::lock_guard<std::mutex> guard(mu_);
  value_ = value;
}

int Target::helper_bad() { return value_; }
