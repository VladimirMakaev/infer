/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

// GNU extern inline definitions are used for inlining only: each includer's
// direct calls run its own copy, which calls the getter of that includer.

static int tu_local_gnu_storage;

// null in tu_local_gnu_a.c only
static int* tu_local_gnu_get_a(void) {
#ifdef TU_LOCAL_GNU_A
  return 0;
#else
  return &tu_local_gnu_storage;
#endif
}

// null in tu_local_gnu_b.c only
static int* tu_local_gnu_get_b(void) {
#ifdef TU_LOCAL_GNU_B
  return 0;
#else
  return &tu_local_gnu_storage;
#endif
}

extern inline __attribute__((gnu_inline, always_inline)) int* tu_local_gnu_wrap_a(
    void) {
  return tu_local_gnu_get_a();
}

extern inline __attribute__((gnu_inline, always_inline)) int* tu_local_gnu_wrap_b(
    void) {
  return tu_local_gnu_get_b();
}

// The function's own definition, which its address refers to, is the one in
// tu_local_gnu_lib.c.
extern inline __attribute__((gnu_inline, always_inline)) int* tu_local_gnu_ext(
    void) {
  return tu_local_gnu_get_a();
}
