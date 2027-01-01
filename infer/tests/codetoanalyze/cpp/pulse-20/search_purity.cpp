/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <optional>
#include <utility>
#include <vector>

// A read-only search gives the same answer when it is repeated over the same,
// unchanged elements. A change of the elements, of the predicate or of its key
// makes the repeated search independent of the first one.

namespace search_purity {

struct Item {
  int key;
  std::optional<int> owner;
};

struct Bag {
  std::vector<Item> items;

  const Item* free_item() const {
    auto it = std::ranges::find_if(
        items, [](const Item& item) { return !item.owner.has_value(); });
    return it == items.end() ? nullptr : &*it;
  }

  const Item* free_item_by_iterators() const {
    auto it = std::find_if(items.begin(), items.end(), [](const Item& item) {
      return !item.owner.has_value();
    });
    return it == items.end() ? nullptr : &*it;
  }

  const Item* zero_key() const {
    auto it = std::ranges::find_if(
        items, [](const Item& item) { return item.key == 0; });
    return it == items.end() ? nullptr : &*it;
  }

  const Item* with_key(int key) const {
    auto it = std::ranges::find_if(
        items, [key](const Item& item) { return item.key == key; });
    return it == items.end() ? nullptr : &*it;
  }

  Item* free_item_for_update() {
    auto it = std::ranges::find_if(
        items, [](const Item& item) { return !item.owner.has_value(); });
    return it == items.end() ? nullptr : &*it;
  }
};

Bag make_bag();
void reassign_owners(Bag& bag);

std::optional<Bag> with_free_item(Bag bag) {
  if (bag.free_item() == nullptr) {
    return std::nullopt;
  }
  return bag;
}

std::optional<Bag> with_free_item_by_iterators(Bag bag) {
  if (bag.free_item_by_iterators() == nullptr) {
    return std::nullopt;
  }
  return bag;
}

int search_again_after_check_ok() {
  auto bag = with_free_item(make_bag());
  if (!bag) {
    return 0;
  }
  return bag->free_item()->key;
}

int search_again_by_iterators_after_check_ok() {
  auto bag = with_free_item_by_iterators(make_bag());
  if (!bag) {
    return 0;
  }
  return bag->free_item_by_iterators()->key;
}

int search_same_object_twice_ok() {
  Bag bag = make_bag();
  if (bag.free_item() == nullptr) {
    return 0;
  }
  return bag.free_item()->key;
}

int search_same_key_twice_ok(int key) {
  Bag bag = make_bag();
  if (bag.with_key(key) == nullptr) {
    return 0;
  }
  return bag.with_key(key)->key;
}

int search_known_item_again_ok() {
  Bag bag{{{1, std::nullopt}}};
  auto checked = with_free_item(bag);
  if (!checked) {
    return 0;
  }
  return checked->free_item()->key;
}

int search_empty_bad() {
  Bag bag;
  return bag.free_item()->key;
}

int search_empty_by_iterators_bad() {
  Bag bag;
  return bag.free_item_by_iterators()->key;
}

int search_after_owners_set_bad() {
  auto bag = with_free_item(make_bag());
  if (!bag) {
    return 0;
  }
  for (Item& item : bag->items) {
    item.owner = 1;
  }
  return bag->free_item()->key;
}

int search_by_iterators_after_owners_set_bad() {
  auto bag = with_free_item_by_iterators(make_bag());
  if (!bag) {
    return 0;
  }
  for (Item& item : bag->items) {
    item.owner = 1;
  }
  return bag->free_item_by_iterators()->key;
}

int search_after_element_write_bad() {
  Bag bag{{{1, std::nullopt}}};
  auto checked = with_free_item(bag);
  if (!checked) {
    return 0;
  }
  checked->items[0].owner = 1;
  return checked->free_item()->key;
}

int search_after_unknown_change_bad() {
  auto bag = with_free_item(make_bag());
  if (!bag) {
    return 0;
  }
  reassign_owners(*bag);
  return bag->free_item()->key;
}

int search_after_clear_bad() {
  auto bag = with_free_item(make_bag());
  if (!bag) {
    return 0;
  }
  bag->items.clear();
  return bag->free_item()->key;
}

int search_other_predicate_bad() {
  auto bag = with_free_item(make_bag());
  if (!bag) {
    return 0;
  }
  return bag->zero_key()->key;
}

int search_other_key_bad(int key) {
  Bag bag = make_bag();
  if (bag.with_key(key) == nullptr) {
    return 0;
  }
  return bag.with_key(key + 1)->key;
}

// FP: the first search hands out a mutable element, which may have been
// written before the second search, so the two are not related
int FP_search_again_after_mutable_result_ok() {
  Bag bag = make_bag();
  if (bag.free_item_for_update() == nullptr) {
    return 0;
  }
  return bag.free_item_for_update()->key;
}

} // namespace search_purity
