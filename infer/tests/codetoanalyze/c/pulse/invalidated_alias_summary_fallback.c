/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdlib.h>

// Two cells of one array that are one address in the caller, as in
// codetoanalyze/cpp/pulse/invalidated_alias_summary_fallback.cpp, but the callee frees the
// address of element 0. With `a` from `malloc` that frees the whole block, and Pulse does not
// relate the element address to the allocation of `a`: applying the summary under the alias
// would free the element and leak the block. The call stays unknown instead.

struct elem {
  int k;
};

int read_element_free_first(struct elem* a, int i) {
  int k = a[i].k;
  free(&a[0]);
  return 1 + (k - k);
}

void free_first_element_after_aliased_read_ok(void) {
  struct elem* a = (struct elem*)malloc(2 * sizeof(struct elem));
  if (a == NULL) {
    return;
  }
  a[0].k = 1;
  a[1].k = 2;
  read_element_free_first(a, 0);
}

// Known false positive: as above, so the call is treated as unknown and the value it returns is
// forgotten.
void FP_free_first_element_return_unchanged_ok(void) {
  struct elem* a = (struct elem*)malloc(2 * sizeof(struct elem));
  if (a == NULL) {
    return;
  }
  a[0].k = 1;
  a[1].k = 2;
  if (read_element_free_first(a, 0) == 0) {
    int* q = NULL;
    *q = 1;
  }
}
