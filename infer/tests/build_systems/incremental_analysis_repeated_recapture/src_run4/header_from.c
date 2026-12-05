/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "shared_pointer.h"

void deref_of_header_definition_bad(void) {
  int* x = header_null_source();
  *x = 1;
}
