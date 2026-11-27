/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "copy_reference_retention.h"
#include <new>
namespace copy_reference_retention {

void empty_copy_then_loop_bad() {
  Items items;
  read_items_by_value(items);
  for (const auto& item : items) {
    (void)item;
  }
}

void maybe_empty_copy_then_loop_bad(bool populate) {
  Items items;
  if (populate) {
    items.push_back(std::make_shared<Element>());
  }
  read_items_by_value(items);
  for (const auto& item : items) {
    (void)item;
  }
}

void nonempty_copy_then_loop_bad() {
  Items items{std::make_shared<Element>()};
  read_items_by_value(items);
  for (const auto& item : items) {
    (void)item;
  }
}

void empty_reference_then_loop_ok() {
  Items items;
  read_items_by_reference(items);
  for (const auto& item : items) {
    (void)item;
  }
}

void modifying_copy_needed_ok() {
  Items items{std::make_shared<Element>()};
  modify_local_items(items);
  // Keep the post-copy source use without relying on an unrelated iterator-loop gap.
  (void)items.size();
}

Items empty_return_after_copy_bad() {
  Items items;
  for (const auto& item : items) {
    (void)item;
  }
  read_items_by_value(items);
  for (const auto& item : items) {
    (void)item;
  }
  return items;
}

Items populate_return_after_copy_bad(const std::vector<int>& input) {
  Items items;
  for (const auto& value : input) {
    items.push_back(std::make_shared<Element>());
    (void)value;
  }
  for (const auto& item : items) {
    (void)item;
  }
  read_items_by_value(items);
  for (const auto& item : items) {
    (void)item;
  }
  return items;
}

Items modifying_callback_copy_needed_ok() {
  Items items{std::make_shared<Element>()};
  modify_each_item(items);
  return items;
}

Items retaining_copy_needed_ok() {
  Items items{std::make_shared<Element>()};
  retain_items(items);
  return items;
}

Items source_lifetime_copy_needed_ok() {
  Items items{std::make_shared<Element>()};
  source_to_replace = &items;
  replace_source_and_read_copy(items);
  return items;
}

Items modifying_sibling_copy_needed_ok(bool modify) {
  Items items{std::make_shared<Element>()};
  read_or_modify_items_by_value(items, modify);
  return items;
}

Items sibling_source_mutation_copy_needed_ok() {
  Items items{std::make_shared<Element>()};
  read_copy_while_clearing_source(items, items);
  return items;
}

Items source_destroyed_until_call_returns_copy_needed_ok() {
  Items items{std::make_shared<Element>()};
  source_to_replace = &items;
  destroy_source_and_read_private_copy(items);
  // Preserve the ended source lifetime at the call checkpoint, then reconstruct it
  // before returning and before the caller's implicit destructor.
  new (&items) Items();
  return items;
}

Items caught_exception_copy_needed_ok(bool throw_path) {
  Items items{std::make_shared<Element>()};
  try {
    read_or_throw_after_modifying_copy(items, throw_path);
  } catch (int) {
  }
  return items;
}

Items stopped_sibling_copy_needed_ok(bool stop_path) {
  Items items{std::make_shared<Element>()};
  read_or_stop_after_modifying_copy(items, stop_path);
  return items;
}

Items caught_exception_source_lifetime_ok(bool throw_path) {
  Items items{std::make_shared<Element>()};
  source_to_replace = &items;
  try {
    read_or_throw_after_destroying_source(items, throw_path);
  } catch (int) {
    new (&items) Items();
  }
  return items;
}

} // namespace copy_reference_retention
