/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "shared.h"

int null_input_a_bad() { return rank_test(nullptr); }

int valid_input_a_ok() {
  int value = 0;
  return rank_test(&value);
}
