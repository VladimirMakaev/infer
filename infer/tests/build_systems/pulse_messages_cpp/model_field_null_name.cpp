/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <initializer_list>
#include <memory>
#include <optional>
#include <string>
#include <vector>

// The length of an empty string and the size of an empty container are zero, like the null pointer.
// When the caller cannot reach the null pointer, that zero must not be named as the value that is
// dereferenced.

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

// the reader is the caller's own, so its null member is still named
int empty_path_reader_member_bad() {
  Config c;
  Reader r(c.path);
  return r.read();
}

struct ItemsReader {
  explicit ItemsReader(const std::vector<int>& items) {
    if (!items.empty()) {
      h_ = std::make_unique<Handle>();
    }
  }
  int read() { return h_->v; }
  std::unique_ptr<Handle> h_;
};

int read_items(const std::vector<int>& items) {
  ItemsReader r(items);
  return r.read();
}

int empty_items_bad() {
  std::vector<int> items;
  return read_items(items);
}

int set_items_ok() {
  std::vector<int> items{1};
  return read_items(items);
}

struct Inputs {
  std::string path;
  std::vector<int> items;
};

int read_either(const Inputs& in, bool use_path) {
  if (use_path) {
    Reader r(in.path);
    return r.read();
  }
  ItemsReader r(in.items);
  return r.read();
}

// each branch leaves a different reader's handle null: two reports at the call, one per reader,
// even though they now read the same
int either_input_empty_bad(bool use_path) {
  Inputs in;
  if (use_path) {
    in.items.push_back(1);
  } else {
    in.path = "x";
  }
  return read_either(in, use_path);
}

int both_inputs_set_ok(bool use_path) {
  Inputs in{"x", {1}};
  return read_either(in, use_path);
}

struct GateReader {
  explicit GateReader(const std::optional<int>& gate) {
    if (gate.has_value()) {
      h_ = std::make_unique<Handle>();
    }
  }
  int read() { return h_->v; }
  std::unique_ptr<Handle> h_;
};

int read_gated(const std::optional<int>& gate) {
  GateReader r(gate);
  return r.read();
}

struct Gated {
  std::optional<int> gate;
};

// the flag of an optional is not a length or a size: the optional is named as the null
int empty_gate_bad() {
  Gated g;
  return read_gated(g.gate);
}

int set_gate_ok() {
  Gated g{1};
  return read_gated(g.gate);
}

// the reader is the caller's own, so its null member is still named
int empty_gate_reader_member_bad() {
  Gated g;
  GateReader r(g.gate);
  return r.read();
}

// the optional holds a null pointer, which is still named
int engaged_null_pointer_bad() {
  std::optional<Handle*> p(nullptr);
  return p.value()->v;
}

struct ListReader {
  explicit ListReader(std::initializer_list<int> l) {
    if (l.size() != 0) {
      h_ = std::make_unique<Handle>();
    }
  }
  int read() { return h_->v; }
  std::unique_ptr<Handle> h_;
};

int read_list(std::initializer_list<int> l) {
  ListReader r(l);
  return r.read();
}

// an initializer list keeps its size in a field of its own, which is still named
int empty_list_bad() {
  std::initializer_list<int> l;
  return read_list(l);
}

int set_list_ok() { return read_list({1}); }
