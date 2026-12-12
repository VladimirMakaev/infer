/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdint.h>
#include <stdlib.h>

struct subobject_outer {
  char tag[16];
  char member;
};

void subobject_unknown_use(struct subobject_outer* outer); // no body

// An unknown callee may free the object, but it cannot move it to address 0.
void subobject_address_after_unknown_call_ok() {
  struct subobject_outer* outer = malloc(sizeof(struct subobject_outer));
  if (outer == NULL) {
    return;
  }
  subobject_unknown_use(outer);
  char* member = &outer->member;
  if (member == NULL) {
    int* missing = NULL;
    *missing = 1;
  }
  free(outer);
}

// Only the addresses of allocated objects are protected: a null object stays null.
void subobject_of_null_object_after_unknown_call_bad() {
  struct subobject_outer* outer = NULL;
  subobject_unknown_use(outer);
  outer->tag[0] = 1;
}

// The address of a sub-object is not 0, but its low byte is when the allocation ends in f0.
// Pulse has no model of truncation: converting an address to a narrower integer gives the address
// itself, so the test of the low byte is taken as a test of an address known to be non-null and
// its zero branch is dropped, with or without an unknown call.
void FN_narrowed_subobject_address_after_unknown_call_bad() {
  struct subobject_outer* outer = malloc(sizeof(struct subobject_outer));
  if (outer == NULL) {
    return;
  }
  subobject_unknown_use(outer);
  unsigned char low = (unsigned char)(uintptr_t)&outer->member;
  if (low == 0) {
    int* missing = NULL;
    *missing = 1;
  }
  free(outer);
}

void FN_narrowed_subobject_address_bad() {
  struct subobject_outer* outer = malloc(sizeof(struct subobject_outer));
  if (outer == NULL) {
    return;
  }
  unsigned char low = (unsigned char)(uintptr_t)&outer->member;
  if (low == 0) {
    int* missing = NULL;
    *missing = 1;
  }
  free(outer);
}
