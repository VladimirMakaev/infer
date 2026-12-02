/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "extern_template_local.h"

#define LOCAL_BOX_VALUE 1
#include "extern_template_local_def.h"

namespace explicit_instantiation {

int local_box_bad() {
  int* p = nullptr;
  if (LocalBox<int>{}.get() == 1) {
    return *p;
  }
  return 0;
}

int local_box_ok() {
  int* p = nullptr;
  if (LocalBox<int>{}.get() != 1) {
    return *p;
  }
  return 0;
}

} // namespace explicit_instantiation
