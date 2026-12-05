/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>
#include <utility>

// Guards that own no lock: constructed without a mutex or with std::defer_lock, unlocked, or moved
// from such a guard. Moving one hands over no lock, and destroying one releases none.
namespace empty_guard {

void lock_ref(std::unique_lock<std::mutex>& guard) { guard.lock(); }

void lock_value(std::unique_lock<std::mutex> guard) { guard.lock(); }

class Counter {
  std::mutex mutex_;
  int value_ = 0;

 public:
  void write_ok(int value) {
    std::lock_guard<std::mutex> l(mutex_);
    value_ = value;
  }

  int read_ref_ok(std::unique_lock<std::mutex>& guard) { return value_; }

  int read_value_ok(std::unique_lock<std::mutex> guard) { return value_; }

  int empty_by_reference_bad() {
    std::unique_lock<std::mutex> guard;
    return read_ref_ok(guard);
  }

  int empty_by_value_bad() {
    std::unique_lock<std::mutex> guard;
    return read_value_ok(std::move(guard));
  }

  // no move constructor runs: the parameter is constructed in place
  int prvalue_by_value_bad() { return read_value_ok(std::unique_lock<std::mutex>()); }

  int held_by_value_ok() {
    std::unique_lock<std::mutex> guard(mutex_);
    return read_value_ok(std::move(guard));
  }

  int empty_local_move_bad() {
    std::unique_lock<std::mutex> empty;
    std::unique_lock<std::mutex> moved(std::move(empty));
    return value_;
  }

  int held_local_move_ok() {
    std::unique_lock<std::mutex> held(mutex_);
    std::unique_lock<std::mutex> moved(std::move(held));
    return value_;
  }

  int deferred_by_value_bad() {
    std::unique_lock<std::mutex> guard(mutex_, std::defer_lock);
    return read_value_ok(std::move(guard));
  }

  int deferred_by_reference_bad() {
    std::unique_lock<std::mutex> guard(mutex_, std::defer_lock);
    return read_ref_ok(guard);
  }

  int unlocked_by_value_bad() {
    std::unique_lock<std::mutex> guard(mutex_);
    guard.unlock();
    return read_value_ok(std::move(guard));
  }

  // the first destination still holds the lock when the emptied source is moved again
  int moved_twice_ok() {
    std::unique_lock<std::mutex> held(mutex_);
    std::unique_lock<std::mutex> first(std::move(held));
    return read_value_ok(std::move(held));
  }

  // a callee taking a guard by reference may lock it, and its destructor then releases the lock
  int locked_by_reference_then_released_bad() {
    {
      std::unique_lock<std::mutex> guard(mutex_, std::defer_lock);
      lock_ref(guard);
    }
    return value_;
  }

  // the parameter the callee locks is destroyed at the end of the call's full expression
  int locked_by_value_then_released_bad() {
    std::unique_lock<std::mutex> guard(mutex_, std::defer_lock);
    lock_value(std::move(guard));
    return value_;
  }
};

class Outer {
  std::mutex mutex_;
  std::mutex other_;
  int value_ = 0;

 public:
  void write_ok(int value) {
    std::lock_guard<std::mutex> l(mutex_);
    value_ = value;
  }

  int read_value_ok(std::unique_lock<std::mutex> guard) { return value_; }

  int outer_after_empty_ok() {
    std::lock_guard<std::mutex> outer(mutex_);
    { std::unique_lock<std::mutex> empty; }
    return value_;
  }

  int outer_after_empty_move_ok() {
    std::lock_guard<std::mutex> outer(mutex_);
    std::unique_lock<std::mutex> empty;
    read_value_ok(std::move(empty));
    return value_;
  }

  int outer_after_deferred_move_ok() {
    std::lock_guard<std::mutex> outer(mutex_);
    std::unique_lock<std::mutex> deferred(other_, std::defer_lock);
    read_value_ok(std::move(deferred));
    return value_;
  }

  int outer_after_unlocked_ok() {
    std::lock_guard<std::mutex> outer(mutex_);
    {
      std::unique_lock<std::mutex> guard(other_);
      guard.unlock();
    }
    return value_;
  }
};

} // namespace empty_guard
