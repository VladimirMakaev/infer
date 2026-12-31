/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <new>

#include "lib/skipped.h"

// Item<PlainTag> and Item<PoolTag> share one record in the type environment, Item<PlainTag>'s, as
// it is translated first. Whether a delete releases the storage must come from the destroyed type
// itself.

int plain_item_value(Item<PlainTag>* item) { return item->value; }

// keeps the storage, constructing a replacement in it
void Item<PoolTag>::operator delete(void* p) { ::new (p) Item<PoolTag>{{0}, 42}; }

void destroy_plain_item(Item<PlainTag>* item) { delete item; }

void destroy_pool_item(Item<PoolTag>* item) { delete item; }

int plain_item_field_after_callee_delete_bad() {
  Item<PlainTag>* item = new Item<PlainTag>();
  int* field = &item->value;
  destroy_plain_item(item);
  return *field;
}

int pool_item_field_after_callee_delete_ok() {
  Item<PoolTag>* item = new Item<PoolTag>();
  int* field = &item->value;
  destroy_pool_item(item);
  return *field;
}

// reported as the null dereference it is, not as a use after delete
int null_deref_after_pool_item_delete_bad() {
  Item<PoolTag>* item = new Item<PoolTag>();
  int* field = &item->value;
  destroy_pool_item(item);
  int value = *field;
  int* null = nullptr;
  return value + *null;
}
