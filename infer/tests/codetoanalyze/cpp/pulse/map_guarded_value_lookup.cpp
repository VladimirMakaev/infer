/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
#include <unordered_map>

// A handle returns its payload only while its shared proxy is ready. The
// callers check a handle, store a copy of it in a map and look it up again.
namespace map_guarded_value {

enum class State { Pending, Ready };

struct Payload {
  int size;
};

struct Proxy {
  State state = State::Pending;
  Payload* data = nullptr;
};

struct Handle {
  std::shared_ptr<Proxy> proxy;
  Payload* get() const {
    return proxy && proxy->state == State::Ready ? proxy->data : nullptr;
  }
};

std::shared_ptr<Proxy> make_ready(Payload* payload) {
  std::shared_ptr<Proxy> proxy = std::make_shared<Proxy>();
  proxy->data = payload;
  proxy->state = State::Ready;
  return proxy;
}

// FP: every lookup of a std::unordered_map returns a fresh element, unrelated
// to the handle emplaced under the same key, so the checked readiness is lost
// and the null branch of the getter is reported on the stored copy.
int FP_lookup_after_checked_insert_ok(Payload* payload) {
  std::unordered_map<int, Handle> map;
  Handle handle{make_ready(payload)};
  if (handle.get() != nullptr) {
    map.emplace(1, handle);
  }
  return map.at(1).get()->size;
}

// FP: the iterator returned by emplace does not see the emplaced handle
// either: the insertion keeps the argument reachable from the map but does not
// store it as the mapped value.
int FP_emplace_result_after_check_ok(Payload* payload) {
  std::unordered_map<int, Handle> map;
  Handle handle{make_ready(payload)};
  if (handle.get() == nullptr) {
    return 0;
  }
  auto inserted = map.emplace(1, handle);
  return inserted.first->second.get()->size;
}

// the stored copy shares the proxy, so clearing its readiness before the
// lookup makes the stored handle return null
int readiness_cleared_before_lookup_bad(Payload* payload) {
  std::unordered_map<int, Handle> map;
  Handle handle{make_ready(payload)};
  if (handle.get() != nullptr) {
    map.emplace(1, handle);
  }
  handle.proxy->state = State::Pending;
  return map.at(1).get()->size;
}

// a stored handle without a proxy always returns null
int stored_handle_without_proxy_bad() {
  std::unordered_map<int, Handle> map;
  map.emplace(1, Handle());
  return map.at(1).get()->size;
}

// without a map the checked readiness is kept
int checked_handle_without_map_ok(Payload* payload) {
  Handle handle{make_ready(payload)};
  if (handle.get() == nullptr) {
    return 0;
  }
  return handle.get()->size;
}

// a reference returned by one lookup keeps the check made through it
int checked_reference_ok(std::unordered_map<int, Handle>& map) {
  const Handle& stored = map.at(1);
  if (stored.get() == nullptr) {
    return 0;
  }
  return stored.get()->size;
}

// storing through the reference returned by one lookup keeps the check
int store_through_reference_ok(Payload* payload) {
  std::unordered_map<int, Handle> map;
  Handle handle{make_ready(payload)};
  Handle& slot = map[1];
  if (handle.get() == nullptr) {
    return 0;
  }
  slot = handle;
  return slot.get()->size;
}

} // namespace map_guarded_value
