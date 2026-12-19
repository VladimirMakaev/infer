/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <memory>
#include <optional>
#include <string>
#include <vector>

// Messages do not name the fields in which Pulse's models keep the length of a string or the size
// of a container. Reports that the names told apart must stay apart, and reports that read the
// same with the names must still be merged.

struct Handle {
  int v;
};

struct GateReader {
  explicit GateReader(const std::optional<int>& gate) {
    if (gate.has_value()) {
      h_ = std::make_unique<Handle>();
    }
  }
  explicit GateReader(Handle* const& gate) {
    if (gate) {
      h_ = std::make_unique<Handle>();
    }
  }
  int read() const { return h_->v; }
  std::unique_ptr<Handle> h_;
};

int read_gate(const std::optional<int>& gate) {
  GateReader r(gate);
  return r.read();
}

int read_gate(Handle* const& gate) {
  GateReader r(gate);
  return r.read();
}

struct OptionalGate {
  std::optional<int> gate;
};

struct PointerGate {
  Handle* gate;
};

template <class G>
G unknown_gate();

// the two instances report the same issue on the same line, and the optional is named like the
// pointer: one report
template <class G>
int any_gate_bad() {
  G g = unknown_gate<G>();
  return read_gate(g.gate);
}

template int any_gate_bad<OptionalGate>();
template int any_gate_bad<PointerGate>();

struct PathReader {
  explicit PathReader(const std::string& path) {
    if (!path.empty()) {
      h_ = std::make_unique<Handle>();
    }
  }
  int read() const { return h_->v; }
  std::unique_ptr<Handle> h_;
};

struct ItemsReader {
  explicit ItemsReader(const std::vector<int>& items) {
    if (!items.empty()) {
      h_ = std::make_unique<Handle>();
    }
  }
  int read() const { return h_->v; }
  std::unique_ptr<Handle> h_;
};

int read_gate(const std::string& gate) {
  PathReader r(gate);
  return r.read();
}

int read_gate(const std::vector<int>& gate) {
  ItemsReader r(gate);
  return r.read();
}

struct PathGate {
  std::string gate;
};

struct ItemsGate {
  std::vector<int> gate;
};

// the length of the string and the size of the vector told the two instances apart: two reports,
// even though they read the same
template <class G>
int empty_gate_bad() {
  G g;
  return read_gate(g.gate);
}

template int empty_gate_bad<PathGate>();
template int empty_gate_bad<ItemsGate>();

struct Inputs {
  std::string path;
  std::vector<int> items;
};

int read_either(const Inputs& in, bool use_path) {
  if (use_path) {
    PathReader r(in.path);
    return r.read();
  }
  ItemsReader r(in.items);
  return r.read();
}

// each branch leaves a different reader's handle null: two reports at the call, one per reader,
// even though they read the same
int either_input_empty_bad(bool use_path) {
  Inputs in;
  if (use_path) {
    in.items.push_back(1);
  } else {
    in.path = "x";
  }
  return read_either(in, use_path);
}
