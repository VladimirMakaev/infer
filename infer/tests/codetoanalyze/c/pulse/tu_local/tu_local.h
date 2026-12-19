/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

// Static functions are private to each file that includes this header.

// The body depends on a macro of the includer: the copy of tu_local_null.c and
// the copy of tu_local_valid.c differ, so they must not share a procedure.
static int* tu_local_header_get(void) {
#ifdef TU_LOCAL_HEADER_GET_RETURNS_NULL
  return 0;
#else
  static int storage;
  return &storage;
#endif
}

// Not static, but just as private to each includer, and differing the same way.
__attribute__((internal_linkage)) int* tu_local_attribute_get(void) {
#ifdef TU_LOCAL_HEADER_GET_RETURNS_NULL
  return 0;
#else
  static int storage;
  return &storage;
#endif
}

// The same text in every includer, but each copy calls the copy of
// tu_local_header_get of its own file.
static int* tu_local_header_wrapper(void) { return tu_local_header_get(); }

// The same in every includer.
static int* tu_local_header_null(void) { return 0; }

// Only a prototype: each includer defines its own copy, after its calls.
static int* tu_local_prototype_get(void);

// Only this declaration says static: the definitions, which do not, are
// private to their file too.
static int* tu_local_redeclared_get(void);
