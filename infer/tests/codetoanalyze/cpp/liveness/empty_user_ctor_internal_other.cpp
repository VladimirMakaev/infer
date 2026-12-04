/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

int record_internal_event();

// The member of this file's InternalValue records an event when it is built.
struct InternalPayload {
  int id = record_internal_event();
};

#include "empty_user_ctor_internal.h"

namespace empty_user_ctor_internal_other {

void internal_header_effect_ok() { InternalValue value; }

int dead_scalar_bad(int n) {
  int scaled = n * 2;
  return 0;
}

} // namespace empty_user_ctor_internal_other
