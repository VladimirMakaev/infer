/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <shared_mutex>
#include <string>
#include <vector>

// libc++ defines std::shared_mutex's operations out of line, so they have no body here.
namespace shared_mutex_lookup {

struct Record {
  std::string key;
  int value = 0;

  explicit Record(std::string key) : key(std::move(key)) {}
};

Record* lookup(std::vector<Record>& records, const std::string& key) {
  auto it = std::find_if(records.begin(), records.end(),
                         [&key](Record& record) { return record.key == key; });
  return it == records.end() ? nullptr : &*it;
}

struct Registry {
  std::shared_mutex mutex;
  std::vector<Record> records;

  void add(std::string key) {
    mutex.lock();
    Record record(std::move(key));
    records.push_back(std::move(record));
    mutex.unlock();
  }

  // The key is this call's own copy: comparing it before taking the lock does not make it a string
  // other threads can reach.
  void add_unless(std::string key, const std::string& skipped) {
    if (key == skipped) {
      return;
    }
    mutex.lock();
    Record record(std::move(key));
    records.push_back(std::move(record));
    mutex.unlock();
  }

  Record* find(const std::string& key) {
    mutex.lock_shared();
    Record* record = lookup(records, key);
    mutex.unlock_shared();
    return record;
  }
};

void registered_ok() {
  Registry r;
  r.add("first");
  r.find("first")->value = 1;
}

void never_registered_bad() {
  Registry r;
  r.find("first")->value = 1;
}

void different_key_bad() {
  Registry r;
  r.add("other");
  r.find("first")->value = 1;
}

void registered_unless_ok() {
  Registry r;
  r.add_unless("first", "none");
  r.find("first")->value = 1;
}

// Shared registries: another thread can change the records between add and find.
void shared_registry_bad(Registry& r) {
  r.add("first");
  r.find("first")->value = 1;
}

Registry global_registry;

void global_registry_bad() {
  global_registry.add("first");
  global_registry.find("first")->value = 1;
}

} // namespace shared_mutex_lookup
