/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>
#include <shared_mutex>
#include <string>

// While a thread waits for a lock, others holding it may repoint shared pointers and change shared
// strings. What only this thread can reach, and immutable objects, stay as they were.
namespace lock_models_handoff {

struct SharedState {
  std::shared_mutex mutex;
  const std::string* key;
};

struct StateHandle {
  SharedState* state;
};

// The handle is this call's copy, but the state it points to is shared.
int by_value_handle_bad(StateHandle handle,
                        std::shared_mutex& start,
                        std::shared_mutex& done) {
  const std::string original("initial");
  const std::string expected("initial");
  handle.state->mutex.lock();
  handle.state->key = &original;
  handle.state->mutex.unlock();
  start.unlock();
  done.lock_shared();
  done.unlock_shared();
  handle.state->mutex.lock_shared();
  const bool same = expected == *handle.state->key;
  handle.state->mutex.unlock_shared();
  if (same) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

// A local alias keeps the shared state after the parameter is reassigned.
int reassigned_formal_bad(SharedState* root) {
  SharedState* s = root;
  root = nullptr;
  const std::string original("initial");
  const std::string expected("initial");
  s->mutex.lock();
  s->key = &original;
  s->mutex.unlock();
  s->mutex.lock_shared();
  const bool same = expected == *s->key;
  s->mutex.unlock_shared();
  if (same) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

// The lambda reaches the shared state through its by-reference capture.
int captured_state_bad(SharedState& s) {
  auto reader = [&s] {
    const std::string original("initial");
    const std::string expected("initial");
    s.mutex.lock();
    s.key = &original;
    s.mutex.unlock();
    s.mutex.lock_shared();
    const bool same = expected == *s.key;
    s.mutex.unlock_shared();
    if (same) {
      return 0;
    }
    int* p = nullptr;
    return *p;
  };
  return reader();
}

void maybe_acquire(bool acquire, std::shared_mutex& mutex) {
  if (acquire) {
    mutex.lock_shared();
    mutex.unlock_shared();
  }
}

// The lock is only on a branch this call does not take.
int disabled_acquire_ok(SharedState& s) {
  const std::string original("initial");
  const std::string expected("initial");
  s.key = &original;
  maybe_acquire(false, s.mutex);
  if (expected == *s.key) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

// Inside the critical section, a call that does not take the lock lets no other thread in.
int held_lock_disabled_acquire_ok(SharedState& s) {
  const std::string original("initial");
  const std::string expected("initial");
  s.mutex.lock();
  s.key = &original;
  maybe_acquire(false, s.mutex);
  const bool same = expected == *s.key;
  s.mutex.unlock();
  if (same) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

bool compare_before_acquire(SharedState& s, const std::string& expected) {
  const bool same = expected == *s.key;
  s.mutex.lock_shared();
  s.mutex.unlock_shared();
  return same;
}

// The callee compares before it takes the lock.
int compare_before_acquire_ok(SharedState& s) {
  const std::string original("initial");
  const std::string expected("initial");
  s.key = &original;
  if (compare_before_acquire(s, expected)) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

bool compare_after_acquire(SharedState& s, const std::string& expected) {
  s.mutex.lock_shared();
  const bool same = expected == *s.key;
  s.mutex.unlock_shared();
  return same;
}

// The callee compares after it takes the lock: another thread may have repointed the key.
int compare_after_acquire_bad(SharedState& s) {
  const std::string original("initial");
  const std::string expected("initial");
  s.key = &original;
  if (compare_after_acquire(s, expected)) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

void publish(SharedState& s, const std::string& key) {
  s.mutex.lock();
  s.key = &key;
  s.mutex.unlock();
}

void unpublish(SharedState& s) {
  s.mutex.lock();
  s.key = nullptr;
  s.mutex.unlock();
}

// The pointer to the string was shared, but the string is immutable and compared directly.
int immutable_snapshot_ok(SharedState& s) {
  const std::string original("initial");
  const std::string expected("initial");
  publish(s, original);
  unpublish(s);
  if (expected == original) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

void unpublish_with_adopt(SharedState& s) {
  std::lock_guard<std::shared_mutex> guard(s.mutex, std::adopt_lock);
  s.key = nullptr;
}

// The caller holds the mutex on entry: the adopt_lock guard only releases it.
int adopt_helper_ok(SharedState& s) {
  const std::string original("initial");
  const std::string expected("initial");
  s.key = &original;
  unpublish_with_adopt(s);
  if (expected == original) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

// The caller holds the mutex on entry: adopting it acquires nothing.
int adopt_held_lock_ok(SharedState& s) {
  const std::string original("initial");
  const std::string expected("initial");
  s.key = &original;
  std::lock_guard<std::shared_mutex> guard(s.mutex, std::adopt_lock_t{});
  if (expected == *s.key) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

// The same with the std::adopt_lock global: its initializer has no body in this capture and stays an
// unknown call, which withholds string proofs whatever the guard does.
int FP_adopt_held_lock_global_tag_ok(SharedState& s) {
  const std::string original("initial");
  const std::string expected("initial");
  s.key = &original;
  std::lock_guard<std::shared_mutex> guard(s.mutex, std::adopt_lock);
  if (expected == *s.key) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

} // namespace lock_models_handoff
