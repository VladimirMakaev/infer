/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#if __cplusplus >= 201703L

#include <algorithm>
#include <map>
#include <memory>
#include <mutex>
#include <unordered_map>
#include <unordered_set>
#include <vector>

// A local map of shared_ptr is rebuilt from requests and from the member map, then copy assigned
// into the member and never used again. Its paths have different lengths, and the copy assignment
// on a longer path is part of the copy, not a later use of the local map.

namespace unnecessary_copy_field_owner_cache {

struct Entry {
  int key = 0;
  int weight = 0;
  long stamp = 0;
};

struct Request {
  int handle = 0;
  int weight = 0;
};

bool enabled(int handle); // no body

struct Cache {
  std::map<int, Request> requested_;
  std::unordered_map<int, std::shared_ptr<Entry>> entries_;
  std::mutex requested_lock_;
  std::mutex entries_lock_;
  int max_weight_ = 0;

  std::shared_ptr<Entry> load(int key, int handle, int weight) {
    if (!enabled(handle)) {
      return nullptr;
    }
    auto e = std::make_shared<Entry>();
    e->weight = weight;
    e->key = key;
    return e;
  }

  void rebuilt_map_copied_into_member_bad() {
    std::map<int, Request> requested;
    std::unordered_set<int> loaded;
    int total = 0;
    std::unordered_map<int, std::shared_ptr<Entry>> fresh;
    {
      std::scoped_lock lock(requested_lock_);
      requested = requested_;
      requested_.clear();
    }
    if (requested.empty()) {
      return;
    }
    while (!requested.empty() &&
           requested.begin()->second.weight + total > max_weight_) {
      requested.erase(requested.begin());
    }
    for (const auto& r : requested) {
      if (const auto e = load(r.first, r.second.handle, r.second.weight)) {
        fresh[r.first] = e;
        total += r.second.weight;
      }
    }
    if (max_weight_ - total > 0) {
      std::vector<std::shared_ptr<Entry>> rest;
      for (const auto& [key, e] : entries_) {
        if (loaded.count(key) == 0) {
          rest.push_back(e);
        }
      }
      std::sort(rest.begin(), rest.end(), [](const auto& a, const auto& b) {
        return a->stamp > b->stamp;
      });
      for (auto& e : rest) {
        if (total + e->weight <= max_weight_) {
          total += e->weight;
          fresh[e->key] = e;
        }
      }
    }
    {
      std::scoped_lock lock(entries_lock_);
      entries_ = fresh;
    }
  }

  // the rebuilt map is read after the copy
  size_t rebuilt_map_read_after_copy_ok() {
    std::unordered_map<int, std::shared_ptr<Entry>> fresh;
    for (const auto& r : requested_) {
      if (const auto e = load(r.first, r.second.handle, r.second.weight)) {
        fresh[r.first] = e;
      }
    }
    {
      std::scoped_lock lock(entries_lock_);
      entries_ = fresh;
    }
    return fresh.size();
  }
};

} // namespace unnecessary_copy_field_owner_cache

#endif // __cplusplus >= 201703L
