/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <memory>
#include <vector>

struct ItemHandle {
  int v;
};

struct ItemsReader {
  explicit ItemsReader(const std::vector<int>& items) {
    if (!items.empty()) {
      h_ = std::make_unique<ItemHandle>();
    }
  }
  int read() { return h_->v; }
  std::unique_ptr<ItemHandle> h_;
};

int read_items(const std::vector<int>& items) {
  ItemsReader r(items);
  return r.read();
}

// a default vector is empty, so the reader's handle stays null; the size of
// the vector is read through a load of a field of the model
int empty_items_bad() {
  std::vector<int> items;
  return read_items(items);
}

int filled_items_ok() {
  std::vector<int> items;
  items.push_back(1);
  return read_items(items);
}
