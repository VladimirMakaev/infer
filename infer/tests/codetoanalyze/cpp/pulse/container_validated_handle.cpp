/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <map>
#include <memory>

namespace container_validated_handle {

struct Payload {
  int value;
};

// The mapped type is neither an int nor a pointer, so `find` takes the generic
// associative-container model.
struct Registry {
  std::map<int, std::unique_ptr<Payload>> entries;

  const Payload* find(int handle) const {
    const auto it = entries.find(handle);
    return it == entries.end() ? nullptr : it->second.get();
  }
};

namespace {

// The hook has internal linkage and its only caller, guarded_dispatch_ok, has
// already checked that `handle` is in the registry, so this read-only second
// lookup cannot miss. Pulse judges the hook on its own: the model of `find`
// ignores the key, and the miss branch (`it == end()`) leaves no condition on
// the caller's state, so the null return is reported here as manifest.
int FP_validated_handle_internal_hook_ok(const Registry& registry, int handle) {
  return registry.find(handle)->value;
}

} // namespace

int guarded_dispatch_ok(const Registry& registry, int handle) {
  if (registry.find(handle) == nullptr) {
    return -1;
  }
  return FP_validated_handle_internal_hook_ok(registry, handle);
}

// TRUE POSITIVES: the same lookup with no check, and a definite null.
int unchecked_lookup_bad(const Registry& registry, int handle) {
  return registry.find(handle)->value;
}

int definite_null_bad() {
  const Payload* payload = nullptr;
  return payload->value;
}

} // namespace container_validated_handle
