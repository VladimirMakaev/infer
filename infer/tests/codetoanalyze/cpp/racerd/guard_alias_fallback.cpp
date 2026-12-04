/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>
#include <utility>

namespace guard_alias_fallback {

using Lock = std::unique_lock<std::mutex>;

// guards that one call binds to the same object, however many, are counted like
// any other lock, so a release through one name is never hidden by another
class AliasLimits {
 public:
  void write(int n) {
    std::lock_guard<std::mutex> guard(mu_);
    value_ = n;
  }

  int under_cap_bad() {
    Lock guard(mu_, std::defer_lock), third, fourth;
    [&guard](Lock& same, Lock& c, Lock& d) {
      c = Lock{};
      d = Lock{};
      guard.lock();
      same.unlock();
    }(guard, third, fourth);
    return value_;
  }

  int over_cap_bad() {
    Lock guard(mu_, std::defer_lock), second, third, fourth;
    [&guard](Lock& b, Lock& c, Lock& d, Lock& same) {
      b = Lock{};
      c = Lock{};
      d = Lock{};
      guard.lock();
      same.unlock();
    }(second, third, fourth, guard);
    return value_;
  }

  int over_cap_join_bad(bool pick) {
    Lock guard(mu_), second, third, fourth;
    [&guard, pick](Lock& b, Lock& c, Lock& d, Lock& same) {
      b = Lock{};
      c = Lock{};
      d = Lock{};
      if (pick) {
        guard.unlock();
      } else {
        same.unlock();
      }
    }(second, third, fourth, guard);
    return value_;
  }

  int two_groups_bad() {
    Lock guard(mu_, std::defer_lock), spare;
    [&guard, &spare](Lock& same, Lock& same_spare) {
      spare = Lock{};
      same_spare = Lock{};
      guard.lock();
      same.unlock();
    }(guard, spare);
    return value_;
  }

  int two_groups_snapshot_bad() {
    Lock guard(mu_, std::defer_lock), spare;
    return [&guard, &spare](AliasLimits& self, Lock& same, Lock& same_spare) {
      spare = Lock{};
      same_spare = Lock{};
      guard.lock();
      same.unlock();
      return self.value_;
    }(*this, guard, spare);
  }

  int same_group_three_names_bad() {
    Lock guard(mu_, std::defer_lock);
    [&guard](Lock& same1, Lock& same2) {
      guard.lock();
      same1.unlock();
      same2 = Lock{};
    }(guard, guard);
    return value_;
  }

  int FP_aliased_join_control_ok(bool pick) {
    Lock guard(mu_, std::defer_lock), other;
    [&guard, pick](Lock& same, Lock& out) {
      if (pick) {
        guard.lock();
      } else {
        same.lock();
      }
      out = Lock{};
    }(guard, other);
    return value_;
  }

 private:
  std::mutex mu_;
  int value_;
};

// the same holds when only some paths bind guards to one object
class AliasJoin {
 public:
  void write(int n) {
    std::lock_guard<std::mutex> lock(mu_);
    value_ = n;
  }

  int one_path_over_cap_bad(bool pick) {
    Lock guard(mu_, std::defer_lock), first, second, third;
    [&guard, pick](Lock& same, Lock& a, Lock& b, Lock& c) {
      if (pick) {
        guard.lock();
        same.unlock();
      } else {
        a = Lock{};
        b = Lock{};
        c = Lock{};
        guard.lock();
        same.unlock();
      }
    }(guard, first, second, third);
    return value_;
  }

  int pair_tracked_before_cap_bad(bool pick) {
    Lock guard(mu_, std::defer_lock), first, second, third;
    [&guard, pick](Lock& same, Lock& a, Lock& b, Lock& c) {
      if (pick) {
        guard.lock();
        same.unlock();
      } else {
        guard.lock();
        same.unlock();
        a = Lock{};
        b = Lock{};
        c = Lock{};
      }
    }(guard, first, second, third);
    return value_;
  }

 private:
  std::mutex mu_;
  int value_;
};

// a guard reached through a local pointer is counted like any other lock, on
// every path and around loops, whoever rebinds the pointer
class PointerFlow {
 public:
  void write(int n) {
    std::lock_guard<std::mutex> guard(mu_);
    value_ = n;
  }

  int pointer_join_bad(bool pick) {
    Lock left(mu_, std::defer_lock), right(mu_, std::defer_lock);
    Lock* ptr;
    if (pick) {
      left.lock();
      ptr = &left;
    } else {
      right.lock();
      ptr = &right;
    }
    ptr->unlock();
    return value_;
  }

  int pointer_join_ok(bool pick) {
    Lock left(mu_, std::defer_lock), right(mu_, std::defer_lock);
    Lock* ptr = pick ? &left : &right;
    ptr->lock();
    return value_;
  }

  int pointer_loop_bad(unsigned n) {
    Lock left(mu_), right(mu_, std::defer_lock);
    Lock* ptr = &left;
    while (n-- > 0) {
      ptr->unlock();
      ptr = ptr == &left ? &right : &left;
      ptr->lock();
    }
    ptr->unlock();
    return value_;
  }

  int pointer_loop_ok(unsigned n) {
    Lock left(mu_), right(mu_, std::defer_lock);
    Lock* ptr = &left;
    while (n-- > 0) {
      ptr->unlock();
      ptr = ptr == &left ? &right : &left;
      ptr->lock();
    }
    return value_;
  }

  int pointer_reference_capture_bad() {
    Lock left(mu_, std::defer_lock), right(mu_, std::defer_lock);
    Lock* ptr = &left;
    auto lock_current = [&ptr] { ptr->lock(); };
    ptr = &right;
    lock_current();
    right.unlock();
    return value_;
  }

  int pointer_reference_capture_ok() {
    Lock left(mu_, std::defer_lock), right(mu_);
    Lock* ptr = &left;
    auto observe = [&ptr] { return ptr->owns_lock(); };
    ptr = &right;
    (void)observe();
    return value_;
  }

  int pointer_reference_capture_unlock_bad() {
    Lock left(mu_, std::defer_lock), right(mu_);
    Lock* ptr = &left;
    auto unlock_current = [&ptr] { ptr->unlock(); };
    ptr = &right;
    unlock_current();
    return value_;
  }

  int pointer_indirect_write_bad() {
    Lock left(mu_, std::defer_lock), right(mu_);
    Lock* ptr = &left;
    auto slot = &ptr;
    ptr = &left;
    *slot = &right;
    ptr->unlock();
    return value_;
  }

  int FN_catch_unlock_bad(bool pick) {
    Lock left(mu_, std::defer_lock), right(mu_, std::defer_lock);
    Lock* ptr;
    if (pick) {
      left.lock();
      ptr = &left;
    } else {
      right.lock();
      ptr = &right;
    }
    try {
      [&ptr] { ptr->unlock(); }();
      throw 0;
    } catch (int) {
      return value_;
    }
  }

  template <class F>
  static void recurse(unsigned n, F& f) {
    if (n == 0) {
      f();
    } else {
      recurse(n - 1, f);
    }
  }

  int FN_recursive_forward_bad(unsigned depth) {
    Lock guard(mu_);
    Lock* ptr = &guard;
    auto f = [ptr] { ptr->unlock(); };
    recurse(depth, f);
    return value_;
  }

 private:
  std::mutex mu_;
  int value_;
};

// a closure from elsewhere, a copied pointer, a guard moved into a local and a
// pointer rebound by a callee or a closure are counted like any other lock
class ExtraState {
  static auto make_locker(Lock& guard) {
    return [&guard] { guard.lock(); };
  }

  static auto make_unlocker(Lock& guard) {
    return [&guard] { guard.unlock(); };
  }

  static void lock_through_copy(Lock* p) {
    [p] { p->lock(); }();
  }

  static void lock_through_local(Lock* p) {
    Lock* q = p;
    q->lock();
  }

  static int move_and_read(ExtraState& self, Lock& in) {
    Lock out(std::move(in));
    return self.value_;
  }

 public:
  void write(int n) {
    std::lock_guard<std::mutex> guard(mu_);
    value_ = n;
  }

  int unknown_acquire_ok() {
    Lock guard(mu_, std::defer_lock);
    make_locker(guard)();
    return value_;
  }

  int unknown_release_bad() {
    Lock guard(mu_);
    make_unlocker(guard)();
    return value_;
  }

  int copy_of_pointer_formal_ok() {
    Lock guard(mu_, std::defer_lock);
    lock_through_copy(&guard);
    return value_;
  }

  int read_after_transfer_ok() {
    Lock guard(mu_);
    return move_and_read(*this, guard);
  }

  int FN_read_after_empty_transfer_bad() {
    Lock guard(mu_, std::defer_lock);
    return move_and_read(*this, guard);
  }

  int unlocked_through_member_pointer_bad() {
    Lock guard(mu_);
    saved_ = &guard;
    saved_->unlock();
    return value_;
  }

  int unlocked_through_stashed_pointer_bad() {
    Lock guard(mu_);
    stash(&guard);
    release_stashed();
    return value_;
  }

  int stashed_pointer_not_released_ok() {
    Lock guard(mu_);
    stash(&guard);
    return value_;
  }

  int untracked_lock_then_unlock_bad() {
    Lock guard(mu_, std::defer_lock);
    lock_through_local(&guard);
    guard.unlock();
    return value_;
  }

  int untracked_lock_ok() {
    Lock guard(mu_, std::defer_lock);
    lock_through_local(&guard);
    return value_;
  }

  int mutated_closure_called_twice_bad() {
    Lock first(other_), second(mu_);
    Lock* ptr = &first;
    auto f = [ptr, &second]() mutable {
      ptr->unlock();
      ptr = &second;
    };
    f();
    f();
    return value_;
  }

  int mutated_closure_called_once_ok() {
    Lock first(other_), second(mu_);
    Lock* ptr = &first;
    auto f = [ptr, &second]() mutable {
      ptr->unlock();
      ptr = &second;
    };
    f();
    return value_;
  }

  int rebind_reference_in_callee_bad() {
    Lock first(other_, std::defer_lock), second(mu_);
    Lock* ptr = &first;
    [&ptr, &second] { ptr = &second; }();
    ptr->unlock();
    return value_;
  }

  int rebind_reference_in_plain_callee_bad() {
    Lock first(other_, std::defer_lock), second(mu_);
    Lock* ptr = &first;
    rebind(ptr, second);
    ptr->unlock();
    return value_;
  }

 private:
  static void rebind(Lock*& ptr, Lock& guard) { ptr = &guard; }
  void stash(Lock* guard) { saved_ = guard; }
  void release_stashed() { saved_->unlock(); }
  Lock* saved_;
  std::mutex mu_, other_;
  int value_;
};

// an unbound capture aliasing a formal is counted like any other lock, also at
// the accesses of the closure
class UnknownAlias {
  static auto make_releasing_reader(Lock& capture) {
    return [&capture](UnknownAlias& self, Lock& argument) {
      capture.lock();
      argument.unlock();
      return self.value_;
    };
  }

  static auto make_guarded_reader(Lock& capture) {
    return [&capture](UnknownAlias& self) {
      capture.lock();
      const int result = self.value_;
      capture.unlock();
      return result;
    };
  }

 public:
  void write(int n) {
    std::lock_guard<std::mutex> guard(mu_);
    value_ = n;
  }

  int unknown_alias_snapshot_bad() {
    Lock guard(mu_, std::defer_lock);
    return make_releasing_reader(guard)(*this, guard);
  }

  int unknown_snapshot_ok() {
    Lock guard(mu_, std::defer_lock);
    return make_guarded_reader(guard)(*this);
  }

  int direct_alias_snapshot_bad() {
    Lock guard(mu_, std::defer_lock);
    return [&guard](UnknownAlias& self, Lock& argument) {
      guard.lock();
      argument.unlock();
      return self.value_;
    }(*this, guard);
  }

 private:
  std::mutex mu_;
  int value_;
};

} // namespace guard_alias_fallback
