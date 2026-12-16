/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdint.h>

// Seen by the callers in formal_named_this.c only through its summary.
int compare_address_bits(uintptr_t a, uintptr_t b) {
  if (a == b) {
    return 1;
  }
  return 0;
}
