/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#define TRIVIAL_DESTRUCTOR_OWNER_UNKNOWN_DESTRUCTOR
#include "trivial_destructor_owner_tu.h"

namespace trivial_destructor_owner_tu {

void same_name_unknown_destructor_may_write_bad() {
  int x = 0;
  { SharedNameHolder holder{&x}; }
  if (x != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

} // namespace trivial_destructor_owner_tu
