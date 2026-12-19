/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#define TU_LOCAL_GNU_A
#include "tu_local_gnu.h"

// the inlined copy calls this file's getter, which returns null
int tu_local_gnu_wrap_a_in_a_bad(void) { return *tu_local_gnu_wrap_a(); }

int tu_local_gnu_wrap_b_in_a_ok(void) { return *tu_local_gnu_wrap_b(); }

int tu_local_gnu_ext_call_in_a_bad(void) { return *tu_local_gnu_ext(); }

// the address is the one of the definition in tu_local_gnu_lib.c
int tu_local_gnu_ext_address_in_a_ok(void) {
  int* (*get)(void) = tu_local_gnu_ext;
  return *get();
}
