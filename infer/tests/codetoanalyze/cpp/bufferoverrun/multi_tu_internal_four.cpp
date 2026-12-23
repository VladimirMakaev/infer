/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#define MULTI_TU_INTERNAL_INDEX 4
#include "multi_tu_internal.h"

int multi_tu_internal_class_Bad() {
  int a[2] = {};
  if (MultiTuInternal::k == 4) {
    return a[4];
  }
  return 0;
}

int multi_tu_internal_template_Bad() {
  int a[2] = {};
  if (MultiTuInternalTemplate<int>::k == 4) {
    return a[4];
  }
  return 0;
}

int multi_tu_internal_argument_Bad() {
  int a[2] = {};
  if (MultiTuExternalTemplate<MultiTuInternalArg>::k == 4) {
    return a[4];
  }
  return 0;
}
