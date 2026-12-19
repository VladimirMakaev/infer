/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <initializer_list>
#include <memory>
#include <optional>
#include <vector>

// A standard library payload built from an initializer list is not built by
// the payload's constructor models, so the size of the list stays unknown.
// The element type is local to this file, so that no other file of the suite
// captures the list constructor of the vector.
namespace optional_std_payload_list {

struct Item {
  int value;
};

// reachable with a non-empty list
int emplace_vector_from_list_bad(std::initializer_list<Item> list) {
  std::optional<std::vector<Item>> o;
  o.emplace(list);
  if (!o->empty()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// reachable with a non-empty list
int make_shared_vector_from_list_bad(std::initializer_list<Item> list) {
  auto v = std::make_shared<std::vector<Item>>(list);
  if (!v->empty()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int call_with_one_element() {
  return emplace_vector_from_list_bad({Item{1}}) +
         make_shared_vector_from_list_bad({Item{1}});
}

// The size of a vector built from a list is not known on this route.
int FP_make_shared_vector_from_empty_list_ok() {
  std::initializer_list<Item> empty;
  auto v = std::make_shared<std::vector<Item>>(empty);
  if (!v->empty()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

} // namespace optional_std_payload_list
