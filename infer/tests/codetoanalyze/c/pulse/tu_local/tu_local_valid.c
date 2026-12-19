/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "tu_local.h"

// this file's copy of the header function returns a valid pointer
int tu_local_header_copy_valid_ok(void) { return *tu_local_header_get(); }

int tu_local_attribute_valid_ok(void) { return *tu_local_attribute_get(); }

int tu_local_header_wrapper_valid_ok(void) {
  return *tu_local_header_wrapper();
}

int tu_local_prototype_valid_ok(void) { return *tu_local_prototype_get(); }

extern int* tu_local_redeclared_get(void);

int tu_local_redeclared_valid_ok(void) { return *tu_local_redeclared_get(); }

static int tu_local_storage;

static int* tu_local_prototype_get(void) { return &tu_local_storage; }

int* tu_local_redeclared_get(void) { return &tu_local_storage; }
