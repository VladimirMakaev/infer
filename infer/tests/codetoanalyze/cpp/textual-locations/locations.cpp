// Copyright (c) Facebook, Inc. and its affiliates.
//
// This source code is licensed under the MIT license found in the
// LICENSE file in the root directory of this source tree.

#include "locations.h"

int call_header_bad() { return deref_null_in_header_bad(); }

int deref_null_in_source_bad() {
  int* p = nullptr;
  return *p;
}
