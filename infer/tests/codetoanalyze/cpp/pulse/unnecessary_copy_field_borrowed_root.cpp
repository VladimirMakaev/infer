/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <array>
#include <deque>
#include <map>
#include <memory>
#include <string>
#include <tuple>
#include <utility>
#include <vector>

// A copy into a field can only be replaced by a move, so it is unnecessary only
// when the procedure owns the source. Moving from an object reached through a
// reference or pointer local, an iterator or a call result would empty an
// object that someone else still owns.
namespace unnecessary_copy_field_borrowed_root {

struct Item {
  std::string name;
  int count;
};

struct Wrapper {
  std::string name;
};

Item make_item();
Item& item_ref();
std::vector<Item>& all_items();
std::vector<Item> make_items();
std::deque<Item> make_item_deque();
std::map<int, Item> make_item_map();
std::unique_ptr<Item> make_unique_item();
Item& find_item(const std::string& key);

Wrapper field_from_reference_local_ok(std::vector<Item>& items) {
  Item& item = items[1];
  return Wrapper{item.name};
}

Wrapper field_from_iterator_ok(std::map<int, Item>& items) {
  auto it = items.find(1);
  return Wrapper{it->second.name};
}

Wrapper field_from_pointer_local_ok(std::vector<Item>& items) {
  Item* item = &items[0];
  return Wrapper{item->name};
}

// a raw pointer passed by value is owned, but not what it points to
Wrapper field_from_reference_to_pointee_of_param_ok(Item* items) {
  Item& item = *items;
  return Wrapper{item.name};
}

void field_from_range_for_reference_ok(std::vector<Item>& items,
                                       std::vector<Wrapper>& out) {
  for (auto& item : items) {
    out.push_back(Wrapper{item.name});
  }
}

Wrapper field_from_call_result_ok() { return Wrapper{item_ref().name}; }

Wrapper field_from_indexed_call_result_ok() {
  return Wrapper{all_items()[0].name};
}

Wrapper field_from_reference_to_call_result_ok() {
  auto& item = item_ref();
  return Wrapper{item.name};
}

// the pointee is shared with the vector's element
Wrapper field_from_shared_ptr_local_ok(
    std::vector<std::shared_ptr<Item>>& items) {
  std::shared_ptr<Item> item = items[0];
  if (!item) {
    return Wrapper{};
  }
  return Wrapper{item->name};
}

// The caller may still share the pointee, but nothing in this procedure shows
// it, and a parameter passed by value is taken as owned.
Wrapper FP_field_from_by_value_shared_ptr_ok(std::shared_ptr<Item> item) {
  if (!item) {
    return Wrapper{};
  }
  return Wrapper{item->name};
}

struct Registry {
  std::map<int, Item> items;
  std::vector<Item> list;
  Wrapper field_from_member_iterator_ok() {
    auto it = items.find(1);
    return Wrapper{it->second.name};
  }
  Wrapper field_from_reference_to_member_element_ok() {
    Item& item = list[0];
    return Wrapper{item.name};
  }
};

// a local iterator points into the storage of the container, which is not owned
Wrapper field_from_vector_iterator_ok(std::vector<Item>& items) {
  auto it = items.begin();
  return Wrapper{it->name};
}

Wrapper field_from_iterator_of_pointer_param_ok(std::vector<Item>* items) {
  auto it = items->begin();
  return Wrapper{it->name};
}

void field_from_range_for_call_result_ok(std::vector<Wrapper>& out) {
  for (auto& item : all_items()) {
    out.push_back(Wrapper{item.name});
  }
}

Wrapper field_from_reference_to_unique_param_target_ok(
    std::unique_ptr<Item>& item) {
  Item& target = *item;
  return Wrapper{target.name};
}

// the local shared pointer shares its target with the parameter
Wrapper field_from_reference_to_shared_target_ok(
    const std::shared_ptr<Item>& source) {
  std::shared_ptr<Item> item = source;
  Item& target = *item;
  return Wrapper{target.name};
}

Wrapper field_from_element_of_array_param_ok(std::array<Item, 2>& items) {
  Item& item = items[0];
  return Wrapper{item.name};
}

// the reference returned by a function, rather than by a method of an owned
// object, need not lie in its arguments
Wrapper field_from_lookup_with_owned_key_ok() {
  std::string key("key");
  Item& item = find_item(key);
  return Wrapper{item.name};
}

// The decompiled source names the operator* of the iterator rather than a
// dereference, so its root is taken as owned.
Wrapper FP_field_from_dereferenced_vector_iterator_ok(
    std::vector<Item>& items) {
  auto it = items.begin();
  return Wrapper{(*it).name};
}

// the source is owned and not used after the copy: moving into the field is
// the right fix
Wrapper field_from_owned_local_bad() {
  Item item = make_item();
  return Wrapper{item.name};
}

// class objects passed by value are owned, even though they are reached through
// a pointer internally
Wrapper field_from_by_value_param_bad(Item item) { return Wrapper{item.name}; }

Wrapper field_from_nested_by_value_param_bad(std::pair<int, Item> entry) {
  return Wrapper{entry.second.name};
}

Wrapper field_from_reference_to_owned_local_bad() {
  Item item = make_item();
  Item& alias = item;
  return Wrapper{alias.name};
}

Wrapper field_from_pointer_to_owned_local_bad() {
  Item item = make_item();
  Item* alias = &item;
  return Wrapper{alias->name};
}

struct InitFromByValueParamBad {
  std::string name;
  explicit InitFromByValueParamBad(Item item);
};

InitFromByValueParamBad::InitFromByValueParamBad(Item item)
    : name(item.name) {}

struct InitFromIteratorOk {
  std::string name;
  explicit InitFromIteratorOk(std::map<int, Item>& items);
};

InitFromIteratorOk::InitFromIteratorOk(std::map<int, Item>& items)
    : name(items.begin()->second.name) {}

// The storage of an owned container, smart pointer or temporary is owned too,
// whether it is reached directly, through a reference or pointer local, or
// through an iterator.
Wrapper field_from_reference_to_local_element_bad() {
  std::vector<Item> items = make_items();
  Item& item = items[0];
  return Wrapper{item.name};
}

Wrapper field_from_front_of_local_vector_bad() {
  std::vector<Item> items = make_items();
  Item& item = items.front();
  return Wrapper{item.name};
}

Wrapper field_from_pointer_to_back_of_local_vector_bad() {
  std::vector<Item> items = make_items();
  Item* item = &items.back();
  return Wrapper{item->name};
}

Wrapper field_from_data_of_local_vector_bad() {
  std::vector<Item> items = make_items();
  Item* item = items.data();
  return Wrapper{item->name};
}

Wrapper field_from_element_of_by_value_vector_bad(std::vector<Item> items) {
  Item& item = items[0];
  return Wrapper{item.name};
}

Wrapper field_from_element_of_local_copy_bad(const std::vector<Item>& source) {
  std::vector<Item> items = source;
  Item& item = items[0];
  return Wrapper{item.name};
}

void field_from_range_for_over_local_vector_bad(std::vector<Wrapper>& out) {
  std::vector<Item> items = make_items();
  for (auto& item : items) {
    out.push_back(Wrapper{item.name});
  }
}

void field_from_range_for_over_by_value_vector_bad(std::vector<Item> items,
                                                   std::vector<Wrapper>& out) {
  for (auto& item : items) {
    out.push_back(Wrapper{item.name});
  }
}

void field_from_range_for_over_local_copy_bad(std::vector<Item>& source,
                                              std::vector<Wrapper>& out) {
  std::vector<Item> items = source;
  items.push_back(make_item());
  for (auto& item : items) {
    out.push_back(Wrapper{item.name});
  }
}

void field_from_range_for_over_temporary_bad(std::vector<Wrapper>& out) {
  for (auto& item : make_items()) {
    out.push_back(Wrapper{item.name});
  }
}

Wrapper field_from_iterator_of_local_vector_bad() {
  std::vector<Item> items = make_items();
  auto it = items.begin();
  return Wrapper{it->name};
}

Wrapper field_from_iterator_of_by_value_vector_bad(std::vector<Item> items) {
  auto it = items.begin();
  return Wrapper{it->name};
}

Wrapper field_from_iterator_of_local_copy_bad(
    const std::vector<Item>& source) {
  std::vector<Item> items = source;
  auto it = items.begin();
  return Wrapper{it->name};
}

Wrapper field_from_element_of_local_array_bad() {
  std::array<Item, 2> items{{make_item(), make_item()}};
  Item& item = items[0];
  return Wrapper{item.name};
}

Wrapper field_from_element_of_local_deque_bad() {
  std::deque<Item> items = make_item_deque();
  Item& item = items[0];
  return Wrapper{item.name};
}

Wrapper field_from_subscript_of_local_map_bad() {
  std::map<int, Item> items = make_item_map();
  Item& item = items[1];
  return Wrapper{item.name};
}

Wrapper field_from_reference_to_unique_target_bad() {
  std::unique_ptr<Item> item = make_unique_item();
  Item& target = *item;
  return Wrapper{target.name};
}

Wrapper field_from_get_of_local_unique_ptr_bad() {
  std::unique_ptr<Item> item = make_unique_item();
  Item* target = item.get();
  return Wrapper{target->name};
}

Wrapper field_from_reference_to_make_shared_target_bad() {
  auto item = std::make_shared<Item>(make_item());
  Item& target = *item;
  return Wrapper{target.name};
}

// the new object shares the internal values of the string, but not its address
Wrapper field_from_shared_ptr_made_from_reference_bad(const Item& source) {
  auto item = std::make_shared<Item>(source);
  return Wrapper{item->name};
}

// A reference returned by an unknown method of an owned object lies inside it,
// however the object was made, and so does a pointer computed from it.
std::array<Item, 2> make_item_array();
std::tuple<Item, int> make_item_tuple();

struct Holder {
  Item item;
  Item& get();
  void touch();
  static Item& find(Holder& holder);
};

struct BuiltHolder {
  Item item;
  explicit BuiltHolder(int count);
  Item& get();
};

struct Key {
  int key;
  Item& get();
};

Holder make_holder();
void touch_holder(Holder& holder);
void look_at_holder(const Holder& holder);
Item& lookup_holder(Holder& holder);

Wrapper field_from_element_of_factory_array_bad() {
  std::array<Item, 2> items = make_item_array();
  Item& item = items[0];
  return Wrapper{item.name};
}

void field_from_range_for_over_local_array_bad(std::vector<Wrapper>& out) {
  std::array<Item, 2> items{{make_item(), make_item()}};
  for (auto& item : items) {
    out.push_back(Wrapper{item.name});
  }
}

void field_from_range_for_over_factory_array_bad(std::vector<Wrapper>& out) {
  std::array<Item, 2> items = make_item_array();
  for (auto& item : items) {
    out.push_back(Wrapper{item.name});
  }
}

Wrapper field_from_pointer_after_begin_of_local_array_bad() {
  std::array<Item, 2> items{{make_item(), make_item()}};
  Item* item = items.begin() + 1;
  return Wrapper{item->name};
}

Wrapper field_from_getter_of_factory_object_bad() {
  Holder holder = make_holder();
  Item& item = holder.get();
  return Wrapper{item.name};
}

Wrapper field_from_getter_of_constructed_object_bad() {
  BuiltHolder holder(1);
  Item& item = holder.get();
  return Wrapper{item.name};
}

Wrapper field_from_getter_after_free_function_bad() {
  Holder holder;
  touch_holder(holder);
  Item& item = holder.get();
  return Wrapper{item.name};
}

Wrapper field_from_getter_before_free_function_bad() {
  Holder holder;
  Item& item = holder.get();
  touch_holder(holder);
  return Wrapper{item.name};
}

Wrapper field_from_getter_after_const_free_function_bad() {
  Holder holder;
  look_at_holder(holder);
  Item& item = holder.get();
  return Wrapper{item.name};
}

// the variable is dead after the call, but the object still holds the item
Wrapper field_from_getter_of_object_without_destructor_bad() {
  Key key;
  Item& item = key.get();
  return Wrapper{item.name};
}

Wrapper field_from_get_of_local_tuple_bad() {
  std::tuple<Item, int> entry = make_item_tuple();
  Item& item = std::get<0>(entry);
  return Wrapper{item.name};
}

// functions, static member functions and dereference operators need not
// return a part of their argument
Wrapper field_from_lookup_after_method_ok() {
  Holder holder;
  holder.touch();
  Item& item = lookup_holder(holder);
  return Wrapper{item.name};
}

Wrapper field_from_static_lookup_ok() {
  Holder holder;
  Item& item = Holder::find(holder);
  return Wrapper{item.name};
}

struct Table {
  struct iterator {
    Item* current;
    Item& operator*() const;
  };
  iterator begin();
};

Wrapper field_from_unmodelled_iterator_ok(Table& table) {
  Table::iterator it = table.begin();
  Item& item = *it;
  return Wrapper{item.name};
}

// A method of an owned object may return a reference to other storage, e.g. a
// global table, but it is taken as a part of the object.
struct Handle {
  Item& lookup(int key);
};

Wrapper FP_field_from_lookup_method_of_local_handle_ok() {
  Handle handle;
  Item& item = handle.lookup(1);
  return Wrapper{item.name};
}

} // namespace unnecessary_copy_field_borrowed_root
