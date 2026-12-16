/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdint.h>
#include <stdlib.h>

struct pair {
  int a;
  int b;
};

// Compares two addresses as integers, see formal_named_this_bits.c.
int compare_address_bits(uintptr_t a, uintptr_t b);

// In C a parameter spelled `this` is an ordinary integer, not the receiver of a method: it may be
// the stale address of a slot of an earlier frame, which this frame now reuses for its local.
int formal_named_this_bad(uintptr_t this) {
  struct pair local;
  int same = compare_address_bits(this, (uintptr_t)&local.a);
  if (!same) {
    return 0;
  }
  int* crash = NULL;
  return *crash;
}
