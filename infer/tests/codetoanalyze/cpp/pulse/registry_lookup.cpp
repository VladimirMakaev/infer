/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <iterator>
#include <list>
#include <memory>
#include <string>
#include <unordered_map>
#include <vector>

namespace registry_lookup {

struct Item {
  int active = 0;
};

// Keeps its entries in a list and indexes every listed id.
class Store {
  struct Entry {
    unsigned long id;
    std::unique_ptr<Item> value;
  };
  std::list<Entry> entries_;
  std::unordered_map<unsigned long, std::list<Entry>::iterator> index_;

 public:
  void insert(unsigned long id) {
    entries_.push_back({id, std::make_unique<Item>()});
    index_.emplace(id, std::prev(entries_.end()));
  }

  Item* get(unsigned long id) {
    auto found = index_.find(id);
    return found == index_.end() ? nullptr : found->second->value.get();
  }

  template <typename F>
  void for_each_id(F&& f) const {
    for (const Entry& entry : entries_) {
      f(entry.id);
    }
  }
};

// FP: every id the store lists is indexed, but the analysis knows nothing of
// the keys of the index, and the miss branch of get() keeps no condition on the
// store, so the null it returns is manifest in the callback
void FP_lookup_listed_id_ok(Store& store) {
  store.for_each_id([&](unsigned long id) { store.get(id)->active = 0; });
}

// the same lookup with an id from the caller, which the analysis cannot tell
// from the one above
void lookup_arbitrary_id_bad(Store& store, unsigned long id) {
  store.get(id)->active = 0;
}

void lookup_checked_ok(Store& store, unsigned long id) {
  if (Item* item = store.get(id)) {
    item->active = 0;
  }
}

void lookup_empty_store_bad() {
  Store store;
  store.get(0)->active = 0;
}

// Returns its children by value, as some command-line parsers do.
struct Node {
  std::string name;
  std::vector<Node*> parsed;

  std::vector<Node*> children_copy() const { return parsed; }

  const std::vector<Node*>& children_ref() const { return parsed; }

  int count() const { return 1; }
};

Node* find_in_copy(const Node& node, const std::string& name) {
  for (Node* child : node.children_copy()) {
    if (child->name == name) {
      return child;
    }
  }
  return nullptr;
}

Node* find_in_ref(const Node& node, const std::string& name) {
  for (Node* child : node.children_ref()) {
    if (child->name == name) {
      return child;
    }
  }
  return nullptr;
}

// FP: the search walks a fresh copy of the children that were just checked,
// and running off the end of the copy keeps no condition on the node, so the
// null it returns is manifest here
int FP_checked_child_in_copy_ok(const Node& parent) {
  const auto children = parent.children_copy();
  if (children.empty() || children.front() == nullptr ||
      children.front()->name != "start") {
    return 0;
  }
  return find_in_copy(parent, "start")->count();
}

// the same search over the children themselves depends on the node, which keeps
// the null latent
int checked_child_in_ref_latent(const Node& parent) {
  const auto& children = parent.children_ref();
  if (children.empty() || children.front() == nullptr ||
      children.front()->name != "start") {
    return 0;
  }
  return find_in_ref(parent, "start")->count();
}

int unguarded_child_in_ref_latent(const Node& parent) {
  return find_in_ref(parent, "start")->count();
}

// manifest only because the search walks a copy; the null trace comes with the
// issue type of the destroyed copy
int unguarded_child_in_copy_bad(const Node& parent) {
  return find_in_copy(parent, "start")->count();
}

int child_of_empty_node_bad() {
  Node parent;
  return find_in_ref(parent, "start")->count();
}

} // namespace registry_lookup
