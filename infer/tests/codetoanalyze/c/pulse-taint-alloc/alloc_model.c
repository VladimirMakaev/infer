/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdlib.h>

// The taint sink on malloc leaves its allocation model unchanged: a failed
// malloc is still null and an allocation that is never freed still leaks.

void malloc_null_case_bad(void) {
  int* p = (int*)malloc(sizeof(int));
  *p = 1;
  free(p);
}

void malloc_leak_bad(void) {
  int* p = (int*)malloc(sizeof(int));
  if (p != NULL) {
    *p = 1;
  }
}
