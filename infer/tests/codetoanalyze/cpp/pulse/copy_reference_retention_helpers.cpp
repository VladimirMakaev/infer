/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "copy_reference_retention.h"
#include <algorithm>
#include <cstdlib>
#include <new>
namespace copy_reference_retention {

void read_items_by_value(Items items) {
  std::for_each(items.begin(), items.end(), [](const Items::value_type& item) { (void)item; });
}

void read_items_by_reference(const Items& items) {
  std::for_each(items.begin(), items.end(), [](const Items::value_type& item) { (void)item; });
}

void modify_local_items(Items items) {
  items.clear();
}

void modify_each_item(Items items) {
  std::for_each(items.begin(), items.end(), [](Items::value_type& item) { item.reset(); });
}

Items retained_items;
void retain_items(Items items) {
  retained_items = std::move(items);
}

int copied_item_count;
Items* source_to_replace;
void replace_source_and_read_copy(Items items) {
  source_to_replace->~Items();
  new (source_to_replace) Items();
  std::for_each(items.begin(), items.end(), [](const Items::value_type& item) {
    (void)item;
    ++copied_item_count;
  });
}

void read_or_modify_items_by_value(Items items, bool modify) {
  if (modify) {
    items.clear();
  }
  std::for_each(items.begin(), items.end(), [](const Items::value_type& item) { (void)item; });
}

void read_copy_while_clearing_source(Items items, Items& source) {
  std::for_each(items.begin(), items.end(), [&](const Items::value_type& item) {
    source.clear();
    copied_item_count += item->value;
  });
}

void destroy_source_and_read_private_copy(Items items) {
  source_to_replace->~Items();
  std::for_each(items.begin(), items.end(), [](const Items::value_type& item) {
    copied_item_count += item->value;
  });
}

void read_or_throw_after_modifying_copy(Items items, bool throw_path) {
  if (throw_path) {
    items.clear();
    throw 1;
  }
  std::for_each(items.begin(), items.end(), [](const Items::value_type& item) { (void)item; });
}

void read_or_stop_after_modifying_copy(Items items, bool stop_path) {
  if (stop_path) {
    items.clear();
    std::abort();
  }
  std::for_each(items.begin(), items.end(), [](const Items::value_type& item) { (void)item; });
}

void read_or_throw_after_destroying_source(Items items, bool throw_path) {
  if (throw_path) {
    source_to_replace->~Items();
    std::for_each(items.begin(), items.end(), [](const Items::value_type& item) {
      copied_item_count += item->value;
    });
    throw 1;
  }
}

} // namespace copy_reference_retention
