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

  // the parameter the callee locks is destroyed at the end of the call's full expression; a lock
  // taken by a callee is not attributed to the guard it was given, so the read counts as protected
  int FN_locked_by_value_then_released_bad() {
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

  // the guard and the one it was moved to both die before the read
  int outer_after_empty_moved_in_scope_ok() {
    std::lock_guard<std::mutex> outer(mutex_);
    {
      std::unique_lock<std::mutex> empty;
      read_value_ok(std::move(empty));
    }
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

using Guard = std::unique_lock<std::mutex>;

static void replace_held(Guard fresh, Guard& old) {
  old.unlock();
  fresh.lock();
}

static void replace_raw_mutex(Guard fresh, std::mutex& old) {
  old.unlock();
  fresh.lock();
}

static void observe(const Guard&) {}

// a guard reached through an alias may own a lock again
struct PointerAlias {
  std::mutex mu;
  int value = 0;

  void write_ok(int x) {
    std::lock_guard<std::mutex> guard(mu);
    value = x;
  }

  int relock_through_pointer_bad() {
    {
      Guard guard(mu);
      Guard* alias = &guard;
      guard.unlock();
      alias->lock();
    }
    return value;
  }

  int relock_through_move_result_bad() {
    {
      Guard guard(mu, std::defer_lock);
      std::move(guard).lock();
    }
    return value;
  }

  int looks_at_move_result_bad() {
    {
      Guard guard(mu, std::defer_lock);
      auto&& alias = std::move(guard);
      alias.lock();
    }
    return value;
  }
};

// a callee that releases one lock and takes another leaves as many held
struct CountCancellation {
  std::mutex first, second;
  int value = 0;

  void write_ok(int x) {
    std::lock_guard<std::mutex> guard(first);
    value = x;
  }

  int same_count_after_call_bad() {
    Guard outer(first);
    {
      Guard deferred(second, std::defer_lock);
      replace_held(std::move(deferred), outer);
    }
    return value;
  }

  int same_count_after_raw_release_bad() {
    first.lock();
    {
      Guard deferred(second, std::defer_lock);
      replace_raw_mutex(std::move(deferred), first);
    }
    return value;
  }
};

// looking at a guard that owns no lock does not make it own one
struct EmptyObserver {
  std::mutex mu;
  int value = 0;

  void write_ok(int x) {
    std::lock_guard<std::mutex> guard(mu);
    value = x;
  }

  int observe_empty_destination_ok() {
    std::lock_guard<std::mutex> outer(mu);
    Guard empty;
    {
      Guard moved(std::move(empty));
      observe(moved);
    }
    return value;
  }

  int query_empty_destination_ok() {
    std::lock_guard<std::mutex> outer(mu);
    Guard empty;
    {
      Guard moved(std::move(empty));
      (void)moved.owns_lock();
    }
    return value;
  }

  // a guard that owns no lock answers false, so no lock is held in either branch
  int queried_empty_then_read_bad() {
    Guard empty;
    if (empty.owns_lock()) {
      (void)0;
    }
    return value;
  }

  int query_empty_in_scope_ok() {
    std::lock_guard<std::mutex> outer(mu);
    {
      Guard empty;
      Guard moved(std::move(empty));
      (void)moved.owns_lock();
    }
    return value;
  }
};

struct ControlFlow {
  std::mutex mu, other;
  int value = 0;

  void write_ok(int x) {
    std::lock_guard<std::mutex> guard(mu);
    value = x;
  }

  int move_empty_at_join_bad(bool take) {
    Guard guard(mu, std::defer_lock);
    if (take) {
      guard.lock();
      guard.unlock();
    }
    Guard moved(std::move(guard));
    return value;
  }

  int move_empty_after_loop_bad(unsigned n) {
    Guard guard(mu, std::defer_lock);
    for (unsigned i = 0; i < n; ++i) {
      guard.lock();
      guard.unlock();
    }
    Guard moved(std::move(guard));
    return value;
  }

  int maybe_try_lock_moved_ok(bool try_it) {
    std::lock_guard<std::mutex> outer(mu);
    Guard deferred(other, std::defer_lock);
    {
      Guard moved(std::move(deferred));
      if (try_it) {
        (void)moved.try_lock();
      }
    }
    return value;
  }

  // the analysis does not follow exceptional edges, so the catch block is unreachable to it
  int FN_caught_after_unlock_bad() {
    Guard guard(mu);
    try {
      guard.unlock();
      throw 1;
    } catch (...) {
      return value;
    }
  }
};

static void save_alias(Guard*& alias, Guard& guard) { alias = &guard; }

static void save_untyped_alias(void*& alias, Guard& guard) { alias = &guard; }

extern void unknown_observer(Guard&);

static void observe_with_lock(Guard&, std::mutex& other) {
  std::lock_guard<std::mutex> locked(other);
}

// lifetimes whose every use cannot be followed are counted as before
struct Probe {
  std::mutex mu, other;
  int value = 0;

  void write_ok(int v) {
    std::lock_guard<std::mutex> lock(mu);
    value = v;
  }

  int direct_alias_bad() {
    {
      Guard guard(mu, std::defer_lock);
      Guard* alias = &guard;
      alias->lock();
    }
    return value;
  }

  // a callee touching no lock can still keep the guard's address
  int escaped_via_lock_free_summary_bad() {
    {
      Guard guard(mu, std::defer_lock);
      Guard* alias = nullptr;
      save_alias(alias, guard);
      alias->lock();
    }
    return value;
  }

  int escaped_via_void_pointer_bad() {
    {
      Guard guard(mu, std::defer_lock);
      void* alias = nullptr;
      save_untyped_alias(alias, guard);
      static_cast<Guard*>(alias)->lock();
    }
    return value;
  }

  int swapped_ownership_bad() {
    Guard held(mu);
    {
      Guard inner;
      inner.swap(held);
    }
    return value;
  }

  int join_of_two_empty_origins_ok(bool take) {
    std::lock_guard<std::mutex> outer(mu);
    Guard source(other, std::defer_lock);
    {
      Guard moved(std::move(source));
      if (take) {
        moved.lock();
        moved.unlock();
      }
    }
    return value;
  }

  int join_of_same_empty_origin_ok(bool take) {
    std::lock_guard<std::mutex> outer(mu);
    Guard source(other, std::defer_lock);
    {
      Guard moved(std::move(source));
      if (take) {
        (void)moved.owns_lock();
      }
    }
    return value;
  }

  int escaped_destination_in_loop_ok(unsigned n) {
    std::lock_guard<std::mutex> outer(mu);
    for (unsigned i = 0; i < n; ++i) {
      Guard source(other, std::defer_lock);
      {
        Guard moved(std::move(source));
        Guard* volatile alias = &moved;
        (void)alias;
      }
      if (i % 2 == 0) {
        return value;
      }
    }
    return 0;
  }

  int escaped_destination_before_move_constructor_ok(unsigned n) {
    for (unsigned i = 0; i < n; ++i) {
      std::lock_guard<std::mutex> outer(mu);
      Guard source(other, std::defer_lock);
      {
        Guard moved(std::move(source));
        if (i == 0) {
          unknown_observer(moved);
          continue;
        }
      }
      return value;
    }
    return 0;
  }

  int late_payment_after_cleanup_bad() {
    Guard source;
    Guard moved(std::move(source));
    {
      Guard unrelated;
      Guard* volatile alias = &unrelated;
      (void)alias;
    }
    observe_with_lock(moved, other);
    return value;
  }

  int late_payment_after_count_saturation_bad() {
    std::mutex first, second, third, fourth, fifth;
    first.lock();
    second.lock();
    third.lock();
    fourth.lock();
    fifth.lock();
    Guard source;
    Guard moved(std::move(source));
    fifth.unlock();
    fourth.unlock();
    third.unlock();
    second.unlock();
    first.unlock();
    observe_with_lock(moved, other);
    return value;
  }
};

} // namespace empty_guard
