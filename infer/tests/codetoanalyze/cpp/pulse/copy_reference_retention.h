/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once
#include <memory>
#include <vector>
namespace copy_reference_retention {

struct Element {
  int value = 0;
};
using Items = std::vector<std::shared_ptr<Element>>;

void read_items_by_value(Items items);
void read_items_by_reference(const Items& items);
void modify_local_items(Items items);
void modify_each_item(Items items);
void retain_items(Items items);
extern Items* source_to_replace;
void replace_source_and_read_copy(Items items);
void read_or_modify_items_by_value(Items items, bool modify);
void read_copy_while_clearing_source(Items items, Items& source);
void destroy_source_and_read_private_copy(Items items);
void read_or_throw_after_modifying_copy(Items items, bool throw_path);
void read_or_stop_after_modifying_copy(Items items, bool stop_path);
void read_or_throw_after_destroying_source(Items items, bool throw_path);

} // namespace copy_reference_retention
