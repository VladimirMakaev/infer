/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <unordered_map>

namespace map_guarded_insert_ref {

struct Payload {
  int level;
};

struct Proxy {
  Payload* data;
  bool ready;
};

struct Ref {
  Proxy* proxy;
  Payload* get() const { return proxy && proxy->ready ? proxy->data : nullptr; }
};

struct InFlight {
  Ref ref;
  bool loading;
};

struct Stream {
  std::unordered_map<int, InFlight> entries;

  void add(int id, Ref ref) {
    if (ref.get() != nullptr) {
      entries.emplace(id, InFlight{ref, true});
    }
  }

  int start(int id) const {
    const auto it = entries.find(id);
    if (it == entries.end() || !it->second.loading) {
      return 0;
    }
    return it->second.ref.get()->level;
  }
};

// FP: the guard on a copy inserted into the map is lost when it is read back
int FP_ready_after_guarded_insert_ok() {
  Payload data{42};
  Proxy proxy{&data, true};
  Stream stream;
  stream.add(1, Ref{&proxy});
  return stream.start(1);
}

int readiness_cleared_after_insert_bad() {
  Payload data{42};
  Proxy proxy{&data, true};
  Stream stream;
  stream.add(1, Ref{&proxy});
  proxy.ready = false;
  return stream.start(1);
}

int direct_null_bad() {
  Ref ref{nullptr};
  return ref.get()->level;
}

} // namespace map_guarded_insert_ref
