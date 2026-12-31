/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <new>

#include "lib/repeated.h"

// Captured twice into one results directory (see the Makefile), first with POOL defined, then
// without. The second capture replaces the record of RepeatedItem and keeps the procedures that
// only the first one defined: each delete must keep what its own capture found. The fields of
// EarlierLaidOut and LaterLaidOut must survive the capture that only declares them (tenv.exp).

#ifdef POOL
// keeps the storage, constructing a replacement in it
void RepeatedItem::operator delete(void* p) noexcept { ::new (p) RepeatedItem{{0}, 42}; }

void destroy_pool_repeated(RepeatedItem* item) { delete item; }

int pool_repeated_field_after_callee_delete_ok() {
  RepeatedItem* item = new RepeatedItem();
  int* field = &item->value;
  destroy_pool_repeated(item);
  return *field;
}

EarlierHolder* earlier_value_initialized() { return new EarlierHolder(); }

LaterLaidOut* later_declared(LaterLaidOut* p) { return p; }
#else
void destroy_plain_repeated(RepeatedItem* item) { delete item; }

int plain_repeated_field_after_callee_delete_bad() {
  RepeatedItem* item = new RepeatedItem();
  int* field = &item->value;
  destroy_plain_repeated(item);
  return *field;
}

LaterHolder* later_value_initialized() { return new LaterHolder(); }

EarlierLaidOut* earlier_declared(EarlierLaidOut* p) { return p; }
#endif
