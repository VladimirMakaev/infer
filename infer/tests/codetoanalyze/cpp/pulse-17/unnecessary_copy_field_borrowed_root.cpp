/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <map>
#include <memory>
#include <optional>
#include <string>
#include <vector>

// The C++17 part of cpp/pulse/unnecessary_copy_field_borrowed_root.cpp: a copy
// into a field is unnecessary only when the procedure owns the source.
namespace unnecessary_copy_field_borrowed_root {

struct Item {
  std::string name;
  int count;
};

struct Wrapper {
  std::string name;
};

std::optional<Item> make_optional_item();
std::map<int, Item> make_item_map();

Wrapper field_from_reference_to_local_optional_bad() {
  std::optional<Item> item = make_optional_item();
  Item& value = *item;
  return Wrapper{value.name};
}

void field_from_binding_over_local_map_bad(std::vector<Wrapper>& out) {
  std::map<int, Item> items = make_item_map();
  for (auto& [key, item] : items) {
    out.push_back(Wrapper{item.name});
  }
}

// the new object shares the internal values of the string, but not its address
Wrapper field_from_unique_ptr_made_from_reference_bad(const Item& source) {
  auto item = std::make_unique<Item>(source);
  return Wrapper{item->name};
}

Wrapper field_from_reference_to_optional_param_ok(std::optional<Item>& item) {
  Item& value = *item;
  return Wrapper{value.name};
}

void field_from_binding_over_map_param_ok(std::map<int, Item>& items,
                                          std::vector<Wrapper>& out) {
  for (auto& [key, item] : items) {
    out.push_back(Wrapper{item.name});
  }
}

struct Holder {
  std::optional<Item> item;
  Wrapper field_from_reference_to_member_optional_ok() {
    Item& value = *item;
    return Wrapper{value.name};
  }
};

} // namespace unnecessary_copy_field_borrowed_root
