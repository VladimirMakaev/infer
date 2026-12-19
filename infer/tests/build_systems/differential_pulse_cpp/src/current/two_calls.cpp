/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <memory>
#include <string>

struct Handle {
  int v;
};

struct Reader {
  explicit Reader(const std::string& p) {
    if (!p.empty()) {
      h_ = std::make_unique<Handle>();
    }
  }
  int read() { return h_->v; }
  std::unique_ptr<Handle> h_;
};

int read_path(const std::string& p) {
  Reader r(p);
  return r.read();
}

struct Config {
  std::string path;
};

// [right] is now empty too: the second call is a new finding, although its
// message reads like the one of the first call
int two_calls_bad(bool choose) {
  Config left;
  Config right;
  if (choose) {
    return read_path(left.path);
  }
  return read_path(right.path);
}
