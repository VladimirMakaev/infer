/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <map>
#include <memory>

namespace container_guarded_helper_latent {

struct Data {
  int value;
};

// The mapped type is neither an int nor a pointer, so `find` takes the generic
// associative-container model.
struct Instances {
  std::map<int, std::unique_ptr<Data>> entries;

  const Data* find(int key) const {
    const auto it = entries.find(key);
    return it == entries.end() ? nullptr : it->second.get();
  }
};

// FN: the helper's end() check is a depth-1 guard: later issues stay latent
int FN_guard_key_then_lookup_other_bad(const Instances& instances,
                                       int key,
                                       int other) {
  if (instances.find(key) == nullptr) {
    return -1;
  }
  return instances.find(other)->value;
}

// FN: the helper's end() check is a depth-1 guard: later issues stay latent
int FN_guard_then_definite_null_bad(const Instances& instances, int key) {
  if (instances.find(key) == nullptr) {
    return -1;
  }
  const Data* data = nullptr;
  return data->value;
}

// TRUE POSITIVES: the same issues after the same end() check made in place,
// and after a guard that does not look anything up.
int same_proc_guard_then_lookup_other_bad(const Instances& instances,
                                          int key,
                                          int other) {
  if (instances.entries.find(key) == instances.entries.end()) {
    return -1;
  }
  return instances.find(other)->value;
}

int same_proc_guard_then_definite_null_bad(const Instances& instances,
                                           int key) {
  if (instances.entries.find(key) == instances.entries.end()) {
    return -1;
  }
  const Data* data = nullptr;
  return data->value;
}

int definite_null_without_lookup_bad(int key) {
  if (key == 0) {
    return -1;
  }
  const Data* data = nullptr;
  return data->value;
}

// The map is empty, so the guard always returns and the null is unreachable.
int empty_map_guard_then_definite_null_ok(int key) {
  std::map<int, int> m;
  if (m.find(key) == m.end()) {
    return -1;
  }
  const Data* data = nullptr;
  return data->value;
}

} // namespace container_guarded_helper_latent
