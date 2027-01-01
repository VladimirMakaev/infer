/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdint>

namespace special_pointer_values {

struct Node {
  int value;
};

// a small address that marks a deleted slot; [new] never returns it
bool is_tombstone(Node* node) { return node == reinterpret_cast<Node*>(1); }

void new_node_tested_as_tombstone_ok() {
  Node* node = new Node();
  if (is_tombstone(node)) {
    return;
  }
  delete node;
}

void new_node_dropped_bad() { new Node(); }

void tombstone_is_tombstone_bad() {
  if (is_tombstone(reinterpret_cast<Node*>(1))) {
    int* p = nullptr;
    *p = 1;
  }
}

// the low bits of an address can be any value of the narrower type
void low_byte_of_new_node_tested_bad() {
  Node* node = new Node();
  if (static_cast<uint8_t>(reinterpret_cast<uintptr_t>(node)) == 16) {
    int* p = nullptr;
    *p = 1;
  }
  delete node;
}

} // namespace special_pointer_values
