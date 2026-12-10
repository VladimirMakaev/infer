/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// defined in internal_linkage_def.c
extern const int internal_linkage_count;

int internal_linkage_count_is_three_ok(void) {
  if (internal_linkage_count != 3) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int internal_linkage_count_is_three_bad(void) {
  if (internal_linkage_count == 3) {
    int* p = 0;
    return *p;
  }
  return 0;
}
