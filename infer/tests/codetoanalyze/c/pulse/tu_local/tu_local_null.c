/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#define TU_LOCAL_HEADER_GET_RETURNS_NULL
#include "tu_local.h"

// this file's copy of the header function returns null
int tu_local_header_copy_null_bad(void) { return *tu_local_header_get(); }

int tu_local_attribute_null_bad(void) { return *tu_local_attribute_get(); }

int tu_local_header_wrapper_null_bad(void) {
  return *tu_local_header_wrapper();
}

// reported whether or not the copies share a procedure
int tu_local_header_same_null_bad(void) { return *tu_local_header_null(); }

// the call goes through the prototype written in the header, the body is below
int tu_local_prototype_null_bad(void) { return *tu_local_prototype_get(); }

static int* tu_local_prototype_get(void) { return 0; }

extern int* tu_local_redeclared_get(void);

int tu_local_redeclared_null_bad(void) { return *tu_local_redeclared_get(); }

int* tu_local_redeclared_get(void) { return 0; }
