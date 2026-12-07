/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdlib.h>

struct Pair {
  int a;
  double b;
};

// a sizeof or an alignof is a size_t: passed, it has that type, not the type it
// measures
void* alloc_double(void) { return malloc(sizeof(double)); }

void* alloc_pair(void) { return malloc(sizeof(struct Pair)); }

void* alloc_pairs(unsigned long n) { return malloc(n * sizeof(struct Pair)); }

void* alloc_aligned(void) { return malloc(_Alignof(struct Pair)); }

// and converted to a narrower integer type, it is cast
int size_as_int(void) {
  char buf[40];
  int n = sizeof(buf);
  return n;
}
