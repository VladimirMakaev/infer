/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include "trivial_destructor_owner_tu.h"

namespace trivial_destructor_owner_tu {

void same_name_trivial_destructor_keeps_pointee_ok() {
  int x = 0;
  { SharedNameHolder holder{&x}; }
  if (x != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

} // namespace trivial_destructor_owner_tu
