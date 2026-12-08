/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "target.h"

int read_bad(Target& object) {
  std::lock_guard<std::mutex> guard(object.mu_);
  return object.helper_bad();
}
