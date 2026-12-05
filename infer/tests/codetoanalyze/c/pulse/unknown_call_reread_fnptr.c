/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>

// An unknown function pointer taking a pointer to const records the call
// without changing what it points to: a field the callee reads after the call
// is the caller's value, as when the code is in one procedure.

typedef struct ObservedBox {
  int* p;
} ObservedBox;

typedef void (*BoxObserver)(const ObservedBox*);

int* get_after_observer(ObservedBox* b, BoxObserver f) {
  f(b);
  return b->p;
}

void read_after_observer(ObservedBox* b, BoxObserver f) {
  f(b);
  int* unused = b->p;
}

void returned_after_observer_bad(BoxObserver f) {
  ObservedBox b = {NULL};
  int* x = get_after_observer(&b, f);
  *x = 1;
}

void field_after_observer_reader_bad(BoxObserver f) {
  ObservedBox b = {NULL};
  read_after_observer(&b, f);
  *b.p = 1;
}

void unchanged_after_observer_reader_ok(BoxObserver f) {
  int o = 0;
  ObservedBox b = {&o};
  read_after_observer(&b, f);
  if (b.p != &o) {
    int* n = NULL;
    *n = 1;
  }
}
