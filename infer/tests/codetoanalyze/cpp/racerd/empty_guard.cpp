/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>
#include <utility>

// A guard moved to another one hands over the lock it owns, if any, and no other: moving a guard
// that owns no lock (constructed without a mutex or with std::defer_lock, unlocked, or moved from)
// leaves no lock held. Destroying a guard that owns no lock still releases one: the FP_ cases.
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

  // the destructor of a guard that owns no lock releases the outer lock
  int FP_outer_after_empty_ok() {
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

  // the guard and the one it was moved to both die before the read, and the pair releases one lock
  int FP_outer_after_empty_moved_in_scope_ok() {
    std::lock_guard<std::mutex> outer(mutex_);
    {
      std::unique_lock<std::mutex> empty;
      read_value_ok(std::move(empty));
    }
    return value_;
  }

  // the guard releases its lock twice: when unlocked, and when destroyed
  int FP_outer_after_unlocked_ok() {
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

  // a guard that owns no lock answers false, so no lock is held in either branch; but owns_lock()
  // counts as a try_lock(), so the true branch counts one, and the join keeps it
  int FN_queried_empty_then_read_bad() {
    Guard empty;
    if (empty.owns_lock()) {
      (void)0;
    }
    return value;
  }

  int FP_query_empty_in_scope_ok() {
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

extern void unknown_lock(Guard&);

// RacerD counts the locks held, not which guard holds them, so a guard that owns no lock releases
// one of the others when destroyed. The move of a guard used to count one more lock, which made up
// for that release: a move that such a release may precede, or follow while the destination
// lives, still counts one.
struct SharedCount {
  std::mutex mu, other;
  int value = 0;

  void write_ok(int v) {
    std::lock_guard<std::mutex> lock(mu);
    value = v;
  }

  int locked_move_then_empty_scope_bad() {
    Guard held(mu);
    Guard moved(std::move(held));
    { Guard empty; }
    moved.unlock();
    return value;
  }

  int unfollowed_phantom_then_empty_scope_bad() {
    Guard source;
    Guard kept(std::move(source));
    Guard* volatile alias = &kept;
    (void)alias;
    { Guard empty; }
    return value;
  }

  int conditional_lock_then_unlocked_scope_bad(bool c) {
    Guard maybe(mu, std::defer_lock);
    if (c) {
      maybe.lock();
    }
    {
      Guard inner(other);
      inner.unlock();
    }
    return value;
  }

  int unfollowed_try_lock_release_ok() {
    std::lock_guard<std::mutex> outer(mu);
    Guard source;
    Guard moved(std::move(source));
    {
      Guard unrelated(other, std::defer_lock);
      if (unrelated.try_lock()) {
        unrelated.unlock();
      }
    }
    return value;
  }

  int locked_move_then_unlock_bad() {
    Guard held(mu);
    Guard moved(std::move(held));
    {
      Guard source;
      Guard inner(std::move(source));
    }
    moved.unlock();
    return value;
  }

  // the lock moved from held counts once, so unlocking moved leaves none
  int locked_move_then_unlock_alone_bad() {
    Guard held(mu);
    Guard moved(std::move(held));
    moved.unlock();
    return value;
  }

  int unfollowed_phantom_survives_bad() {
    Guard empty;
    Guard kept(std::move(empty));
    Guard* volatile alias = &kept;
    (void)alias;
    {
      Guard source;
      Guard inner(std::move(source));
    }
    return value;
  }

  // the address of kept is taken, so its move still counts a lock
  int FN_unfollowed_phantom_alone_bad() {
    Guard empty;
    Guard kept(std::move(empty));
    Guard* volatile alias = &kept;
    (void)alias;
    return value;
  }

  int unfollowed_release_exposed_ok() {
    std::lock_guard<std::mutex> outer(mu);
    Guard source;
    Guard moved(std::move(source));
    {
      Guard unrelated;
      Guard* volatile alias = &unrelated;
      (void)alias;
    }
    return value;
  }

  int followed_release_exposed_ok() {
    std::lock_guard<std::mutex> outer(mu);
    Guard source;
    Guard moved(std::move(source));
    { Guard unrelated; }
    return value;
  }

  int released_before_move_ok() {
    std::lock_guard<std::mutex> outer(mu);
    { Guard unrelated; }
    Guard source;
    Guard moved(std::move(source));
    return value;
  }

  int maybe_locked_bad(bool c) {
    if (c) {
      mu.lock();
    }
    {
      Guard source;
      Guard inner(std::move(source));
    }
    int v = value;
    if (c) {
      mu.unlock();
    }
    return v;
  }

  // the branch is dead: an unlocked guard owns no lock
  int read_under_dead_owns_lock_ok() {
    Guard guard(mu);
    guard.unlock();
    if (guard.owns_lock()) {
      return value;
    }
    return 0;
  }

  // a std::lock_guard releases the lock it acquired
  int lock_guard_scope_then_move_bad() {
    { std::lock_guard<std::mutex> scoped(other); }
    Guard source;
    Guard moved(std::move(source));
    return value;
  }

  int outer_lock_guard_scope_then_move_ok() {
    std::lock_guard<std::mutex> outer(mu);
    { std::lock_guard<std::mutex> scoped(other); }
    Guard source;
    Guard moved(std::move(source));
    return value;
  }

  // the destructor of a move destination is balanced by its move
  int nested_moves_bad() {
    Guard source;
    Guard first(std::move(source));
    { Guard second(std::move(first)); }
    return value;
  }

  // unknown may own a lock the count does not hold
  int unknown_locked_unlocked_while_moved_ok() {
    std::lock_guard<std::mutex> outer(mu);
    Guard unknown(other, std::defer_lock);
    unknown_lock(unknown);
    Guard source;
    Guard moved(std::move(source));
    unknown.unlock();
    return value;
  }
};

// a guard may own a lock the count does not hold, so it and every guard moved to or from it
// count as before
struct UnseenLock {
  std::mutex mu;
  int value = 0;

  void write_ok(int v) {
    std::lock_guard<std::mutex> lock(mu);
    value = v;
  }

  int try_to_lock_moved_ok() {
    Guard source(mu, std::try_to_lock);
    Guard moved(std::move(source));
    return value;
  }

  int try_locked_then_moved_ok() {
    Guard source(mu, std::defer_lock);
    (void)source.try_lock();
    Guard moved(std::move(source));
    return value;
  }

  int locked_by_unknown_then_moved_ok() {
    Guard source(mu, std::defer_lock);
    unknown_lock(source);
    Guard moved(std::move(source));
    return value;
  }

  int locked_through_stored_address_then_moved_ok() {
    Guard source(mu, std::defer_lock);
    Guard* volatile alias = &source;
    unknown_lock(*alias);
    Guard moved(std::move(source));
    return value;
  }

  int locked_through_saved_alias_then_moved_ok() {
    Guard source(mu, std::defer_lock);
    Guard* alias = nullptr;
    save_alias(alias, source);
    unknown_lock(*alias);
    Guard moved(std::move(source));
    return value;
  }

  int by_value_to_unknown_locker_ok() {
    Guard source(mu, std::defer_lock);
    return read_after_unknown_lock(std::move(source));
  }

 private:
  int read_after_unknown_lock(Guard guard) {
    unknown_lock(guard);
    return value;
  }
};

// a guard class annotated scoped_lockable, whose move the analysis does not model: its move counts
// no lock and its destructor releases one, as before
class __attribute__((scoped_lockable)) MovableGuard {
 public:
  explicit MovableGuard(std::mutex* mu) __attribute__((acquire_capability(mu)));
  MovableGuard(MovableGuard&& other);
  ~MovableGuard() __attribute__((release_capability()));
};

struct CustomGuard {
  std::mutex mu;
  int value = 0;

  void write_ok(int v) {
    std::lock_guard<std::mutex> lock(mu);
    value = v;
  }

  int moved_in_scope_bad() {
    MovableGuard held(&mu);
    { MovableGuard moved(std::move(held)); }
    return value;
  }
};

// The only locked write of a field sits while a destination moved from an empty guard lives. That
// write was locked only by the move's count, so the read elsewhere no longer reports: the race is
// real, but the lock-consistency rule needs a locked access.
struct WriteSide {
  std::mutex mu;
  int value = 0;

  void write_under_empty_move(int v) {
    Guard source(mu, std::defer_lock);
    Guard moved(std::move(source));
    value = v;
  }

  int FN_read_elsewhere_bad() { return value; }
};

// the same write without a move, missed before as well
struct WriteSidePlain {
  std::mutex mu;
  int value = 0;

  void write_deferred(int v) {
    Guard guard(mu, std::defer_lock);
    value = v;
  }

  int FN_read_elsewhere_bad() { return value; }
};

struct WriteSideOwned {
  std::mutex mu;
  int value = 0;

  void write_under_owned_move(int v) {
    Guard source(mu);
    Guard moved(std::move(source));
    value = v;
  }

  int read_elsewhere_bad() { return value; }
};

struct WriteSideMixed {
  std::mutex mu;
  int value = 0;

  void write_ok(int v) {
    std::lock_guard<std::mutex> lock(mu);
    value = v;
  }

  void write_under_empty_move(int v) {
    Guard source(mu, std::defer_lock);
    Guard moved(std::move(source));
    value = v;
  }

  int read_elsewhere_bad() { return value; }
};

// A lock this procedure never acquired, here one its caller holds, released near a move that counts
// no lock: the count no longer absorbs it, also in the summary its callers see.
struct ReleasedCallerLock {
  std::mutex mu, other;
  int value = 0;

  void write_ok(int v) {
    std::lock_guard<std::mutex> lock(mu);
    value = v;
  }

  void relock_while_moved() {
    Guard source(other, std::defer_lock);
    Guard moved(std::move(source));
    mu.unlock();
    mu.lock();
  }

  int FP_caller_of_relock_while_moved_ok() {
    std::lock_guard<std::mutex> lock(mu);
    relock_while_moved();
    return value;
  }

  void relock_plain() {
    mu.unlock();
    mu.lock();
  }

  int caller_of_relock_plain_ok() {
    std::lock_guard<std::mutex> lock(mu);
    relock_plain();
    return value;
  }

  // the destructor of a guard that owns no lock releases one, as before
  void relock_with_empty() {
    Guard empty;
    mu.unlock();
    mu.lock();
  }

  int FP_caller_of_relock_with_empty_ok() {
    std::lock_guard<std::mutex> lock(mu);
    relock_with_empty();
    return value;
  }

  void relock_via_callee_while_moved() {
    Guard source(other, std::defer_lock);
    Guard moved(std::move(source));
    relock_plain();
  }

  int FP_caller_of_relock_via_callee_ok() {
    std::lock_guard<std::mutex> lock(mu);
    relock_via_callee_while_moved();
    return value;
  }

  // the callee really releases the caller's lock
  void release_while_moved() {
    Guard source(other, std::defer_lock);
    Guard moved(std::move(source));
    mu.unlock();
  }

  int caller_of_release_while_moved_bad() {
    std::lock_guard<std::mutex> lock(mu);
    release_while_moved();
    return value;
  }

  // called with mu held: the lock the destination takes is counted until the source dies
  int FN_dropped_then_destination_locks_bad() {
    Guard source(other, std::defer_lock);
    {
      Guard moved(std::move(source));
      mu.unlock();
      moved.lock();
    }
    return value;
  }

  int dropped_then_guard_locks_bad() {
    {
      Guard guard(other, std::defer_lock);
      mu.unlock();
      guard.lock();
    }
    return value;
  }

  int FN_destination_locks_then_dies_bad() {
    Guard source(other, std::defer_lock);
    {
      Guard moved(std::move(source));
      moved.lock();
    }
    return value;
  }

  // called with mu held
  int FP_adopt_moved_unlock_under_other_ok() {
    std::lock_guard<std::mutex> lock(other);
    Guard adopted(mu, std::adopt_lock);
    Guard moved(std::move(adopted));
    moved.unlock();
    return value;
  }

  int FP_adopt_unlock_under_other_ok() {
    std::lock_guard<std::mutex> lock(other);
    Guard adopted(mu, std::adopt_lock);
    adopted.unlock();
    return value;
  }

  int adopt_own_moved_unlock_under_other_ok() {
    std::lock_guard<std::mutex> lock(other);
    mu.lock();
    Guard adopted(mu, std::adopt_lock);
    Guard moved(std::move(adopted));
    moved.unlock();
    return value;
  }
};

// the source destroyed in the previous iteration may come before the move, which counts as before
struct MoveInLoop {
  std::mutex mu;
  int value = 0;

  void write_ok(int v) {
    std::lock_guard<std::mutex> lock(mu);
    value = v;
  }

  int FN_move_inside_loop_read_inside_bad(unsigned n) {
    int sum = 0;
    for (unsigned i = 0; i < n; i++) {
      Guard source;
      Guard moved(std::move(source));
      sum += value;
    }
    return sum;
  }
};

} // namespace empty_guard
