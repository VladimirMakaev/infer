/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <string>

// Research probe: a snapshot copied under a lock whose guard code is visible (the lock is taken in
// the guard's constructor, released by unlock() or at the end of the statement) and read after the
// release. *_ok copies are required: a reference would read the shared data unlocked.

namespace unnecessary_copy_required_lock {

struct Record {
  std::string name;
  int id;
};

struct Mutex {
  void lock();
  void unlock();
};

template <class T>
struct Sync {
  struct LockedPtr {
    Sync* parent;
    explicit LockedPtr(Sync* p) : parent(p) { parent->mutex.lock(); }
    ~LockedPtr() {
      if (parent != nullptr) {
        parent->mutex.unlock();
      }
    }
    T* operator->() const { return &parent->data; }
    void unlock() {
      parent->mutex.unlock();
      parent = nullptr;
    }
  };
  LockedPtr wlock() { return LockedPtr(this); }
  Mutex mutex;
  T data;
};

std::size_t observe(const std::string& s);

std::size_t guard_snapshot_read_after_unlock_ok(Sync<Record>& s) {
  auto locked = s.wlock();
  std::string snapshot = locked->name;
  locked.unlock();
  return observe(snapshot);
}

std::size_t temporary_guard_snapshot_ok(Sync<Record>& s) {
  std::string snapshot = s.wlock()->name;
  return observe(snapshot);
}

std::size_t unlocked_snapshot_bad(Sync<Record>& s) {
  std::string snapshot = s.data.name;
  return observe(snapshot);
}

} // namespace unnecessary_copy_required_lock
