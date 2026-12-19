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

// the default string is empty, so the reader's handle stays null
int empty_path_bad() {
  Config c;
  return read_path(c.path);
}

int set_path_ok() {
  Config c{"x"};
  return read_path(c.path);
}

int lambda_empty_path_bad() {
  Config c;
  auto rd = [](const std::string& p) {
    auto r = std::make_unique<Reader>(p);
    return r->read();
  };
  return rd(c.path);
}
