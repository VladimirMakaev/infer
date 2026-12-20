/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "shared.h"

int two_valid_pointer_ok() {
  int x = 0;
  return shared_deref(&x) + shared_checked_deref(&x);
}
