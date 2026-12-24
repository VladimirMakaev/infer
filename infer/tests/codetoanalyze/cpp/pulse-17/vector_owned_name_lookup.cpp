/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <memory>
#include <string_view>
#include <vector>

namespace vector_owned_name_lookup {

struct Value {
  int n = 0;
  void set(int x) { n = x; }
};

struct Property {
  std::string_view name;
  Value value;
  Value* get_value() { return &value; }
};

struct FP_NodeOk {
  std::vector<std::unique_ptr<Property>> properties;

  // FP: unique_ptrs pushed into the member vector are reported as leaked
  explicit FP_NodeOk(std::string_view kind) {
    if (kind == "pair") {
      properties.push_back(std::make_unique<Property>(Property{"first", {}}));
      properties.push_back(std::make_unique<Property>(Property{"second", {}}));
    }
  }

  Property& property(std::size_t i) { return *properties[i]; }
  std::size_t property_count() const { return properties.size(); }
};

struct Graph {
  std::vector<std::unique_ptr<FP_NodeOk>> nodes;

  FP_NodeOk& create_node(std::string_view kind) {
    nodes.push_back(std::make_unique<FP_NodeOk>(kind));
    return *nodes.back();
  }
};

Property* find_property(FP_NodeOk& node, std::string_view name) {
  for (std::size_t i = 0; i < node.property_count(); ++i) {
    if (node.property(i).name == name) {
      return &node.property(i);
    }
  }
  return nullptr;
}

// FP: a name the constructor just pushed is not known to be found by the lookup
void FP_lookup_pushed_name_ok(Graph& graph, int x) {
  auto& node = graph.create_node("pair");
  find_property(node, "first")->get_value()->set(x);
}

void lookup_absent_name_bad(Graph& graph, int x) {
  auto& node = graph.create_node("pair");
  find_property(node, "third")->get_value()->set(x);
}

void explicit_null_bad() {
  Property* property = nullptr;
  property->get_value()->set(9);
}

} // namespace vector_owned_name_lookup
