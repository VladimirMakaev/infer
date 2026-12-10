/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "first_decl_name.h"

// the anonymous namespace of this file is named after it, that of the header
// after the header: the definition carries the name of the declaration
namespace {
const int count = 7;
} // namespace

int read_count() { return count; }

namespace ns {
static const int limit = 3;
// same name as the first declaration: nothing to carry
extern const int limit;

int read_limit() {
  // a block-scope redeclaration has the namespace name too: nothing to carry
  extern const int limit;
  return limit;
}
} // namespace ns
