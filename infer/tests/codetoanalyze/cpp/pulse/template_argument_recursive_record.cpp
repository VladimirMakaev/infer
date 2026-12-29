/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace template_argument_recursive_record {

// a template argument names the record whose fields are being translated

template <class T>
struct Box {
  int* value;
};

struct Node {
  Box<Node> box;
};

int recursive_template_bad() {
  Node n{{nullptr}};
  return *n.box.value;
}

int recursive_template_ok() {
  int value = 1;
  Node n{{&value}};
  return *n.box.value;
}

// the same, in an argument that also mentions an enumeration

enum Color : unsigned char { RED, GREEN };

struct Graph {
  Box<void (*)(Graph*, Color)> edge;
};

int recursive_enum_template_bad() {
  Graph g{{nullptr}};
  return *g.edge.value;
}

int recursive_enum_template_ok() {
  int value = 1;
  Graph g{{&value}};
  return *g.edge.value;
}

int capture_control_bad() {
  int* value = nullptr;
  return *value;
}

} // namespace template_argument_recursive_record
