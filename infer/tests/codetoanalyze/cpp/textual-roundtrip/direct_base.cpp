/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "lib/skipped.h"

// Accessing a field of the base through the derived class names the type SkippedBase (the
// derived-to-base conversion), which adds its record whatever the derived class does.

int direct_base_field_null_bad(SkippedDerived& derived) {
  derived.node = nullptr;
  return *derived.node;
}

int direct_base_field_valid_ok(SkippedDerived& derived) {
  derived.node = &derived.count;
  return *derived.node;
}
