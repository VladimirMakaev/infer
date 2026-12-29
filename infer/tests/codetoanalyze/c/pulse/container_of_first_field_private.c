/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdlib.h>

// the type of the box is known in this file only, see the callers in
// container_of_first_field.c
struct first_field_public_head {
  int kind;
};

struct first_field_private_box {
  struct first_field_public_head head;
  int* data;
};

struct first_field_public_head* first_field_private_make(void) {
  struct first_field_private_box* box =
      malloc(sizeof(struct first_field_private_box));
  if (box == NULL) {
    return NULL;
  }
  box->head.kind = 1;
  box->data = NULL;
  return &box->head;
}
