/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "lib/skipped.h"

// Value-initialization zero-initializes every field of SkippedHolder, including the fields of
// SkippedBase that SkippedDerived inherits. Nothing here names the type SkippedBase, so the type
// environment has no record of it: the Textual export declares it with the fields SkippedDerived's
// record lists under its name.
//
// The code of this suite declares no local variables, assigns no objects and uses no comma
// operator, as the Textual export does not yet declare the builtins and operators those need. The
// holder escapes to a global so that it does not leak.

SkippedHolder* value_init_last_holder;

int value_init_key_zero_bad() {
  return (value_init_last_holder = new SkippedHolder())->derived.key == 0 ? *(int*)nullptr : 0;
}

int value_init_key_nonzero_ok() {
  return (value_init_last_holder = new SkippedHolder())->derived.key != 0 ? *(int*)nullptr : 0;
}
