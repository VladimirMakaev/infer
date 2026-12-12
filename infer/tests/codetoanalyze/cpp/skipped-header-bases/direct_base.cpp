/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "lib/skipped.h"

// Control: a member access through the derived-to-base cast names the type Header, so this file's
// type environment has Header's record in any case (tenv.exp).

int direct_base_null_deref_bad(Impl& i) {
  i.node = nullptr;
  return *i.node;
}

int direct_base_valid_deref_ok(Impl& i) {
  int x = 0;
  i.node = &x;
  return *i.node;
}
