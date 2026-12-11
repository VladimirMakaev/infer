/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "shared.h"

void call_copy_from_shared_header(const SharedHolder& h) {
  copy_from_shared_header_bad(h);
}
