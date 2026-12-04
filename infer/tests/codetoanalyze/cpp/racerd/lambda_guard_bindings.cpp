/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>

namespace lambda_guard_bindings {

using Lock = std::unique_lock<std::mutex>;

struct Holder {
  Lock lock;
};

template <class F>
void call(F f) {
  f();
}

template <class F>
void call_by_ref(F& f) {
  f();
}

template <class F>
void call_through_copy(F f) {
  call(f);
}

// guards that one call binds to the same object are counted like any other lock
class AliasedGuards {
 public:
  void write(int n) {
    std::lock_guard<std::mutex> g(mu_);
    x_ = n;
  }

  int capture_lock_formal_unlock_bad() {
    Lock guard(mu_, std::defer_lock);
    [&guard](Lock& alias) {
      guard.lock();
      alias.unlock();
    }(guard);
    return x_;
  }

  int capture_unlock_formal_relock_ok() {
    Lock guard(mu_);
    [&guard](Lock& b_arg) {
      guard.unlock();
      b_arg.lock();
    }(guard);
    return x_;
  }

  int formal_unlock_capture_relock_ok() {
    Lock guard(mu_);
    [&guard](Lock& b_arg) {
      b_arg.unlock();
      guard.lock();
    }(guard);
    return x_;
  }

  int formal_lock_capture_unlock_bad() {
    Lock guard(mu_, std::defer_lock);
    [&guard](Lock& b_arg) {
      b_arg.lock();
      guard.unlock();
    }(guard);
    return x_;
  }

  int formal_unlock_formal_relock_ok() {
    Lock guard(mu_);
    [](Lock& z_first, Lock& a_second) {
      z_first.unlock();
      a_second.lock();
    }(guard, guard);
    return x_;
  }

  int capture_lock_formal_unlock_read_inside_bad() {
    Lock guard(mu_, std::defer_lock);
    return [&guard](Lock& alias, AliasedGuards& self) {
      guard.lock();
      alias.unlock();
      return self.x_;
    }(guard, *this);
  }

  int capture_unlock_formal_relock_read_inside_ok() {
    Lock guard(mu_);
    return [&guard](Lock& b_arg, AliasedGuards& self) {
      guard.unlock();
      b_arg.lock();
      return self.x_;
    }(guard, *this);
  }

  int paths_disagree_on_order_unlocked_bad(bool c) {
    Lock guard(mu_, std::defer_lock);
    [&guard](Lock& alias, bool c) {
      if (c) {
        guard.lock();
        alias.unlock();
      } else {
        alias.lock();
        guard.unlock();
      }
    }(guard, c);
    return x_;
  }

  int paths_disagree_on_order_locked_ok(bool c) {
    Lock guard(mu_);
    [&guard](Lock& alias, bool c) {
      if (c) {
        guard.unlock();
        alias.lock();
      } else {
        alias.unlock();
        guard.lock();
      }
    }(guard, c);
    return x_;
  }

  int capture_lock_formal_unlock_then_other_lock_bad() {
    Lock guard(mu_, std::defer_lock);
    Lock other(mu2_, std::defer_lock);
    [&guard, &other](Lock& alias) {
      guard.lock();
      alias.unlock();
      other.lock();
      other.unlock();
    }(guard);
    return x_;
  }

 private:
  std::mutex mu_, mu2_;
  int x_;
};

// only a closure built here into a variable binds its captures at a call; the
// guards of any other closure are counted like any other lock
class ClosureReceiver {
 public:
  void write(int n) {
    std::lock_guard<std::mutex> g(mu_);
    x_ = n;
  }

  int saved_closure_bad(Lock& guard, Lock& prior) {
    auto lock = [&guard] { guard.lock(); };
    static const auto saved = lock;
    saved();
    prior.unlock();
    return x_;
  }

  int copied_closure_bad() {
    Lock guard(mu_);
    auto unlock = [&guard] { guard.unlock(); };
    auto copy = unlock;
    copy();
    return x_;
  }

  int copied_closure_ok() {
    Lock guard(mu_);
    auto observe = [&guard] { return guard.owns_lock(); };
    auto copy = observe;
    copy();
    return x_;
  }

  int closure_through_reference_bad() {
    Lock guard(mu_);
    auto unlock = [&guard] { guard.unlock(); };
    auto& alias = unlock;
    alias();
    return x_;
  }

 private:
  std::mutex mu_;
  int x_;
};

// a guard reached through a local reference or pointer is counted like any other
// lock
class CapturedReferences {
 public:
  void write(int n) {
    std::lock_guard<std::mutex> g(mu_);
    x_ = n;
  }

  int init_reference_capture_bad() {
    Lock guard(mu_);
    [&alias = guard] { alias.unlock(); }();
    return x_;
  }

  int reference_capture_bad() {
    Lock guard(mu_);
    auto& alias = guard;
    [&alias] { alias.unlock(); }();
    return x_;
  }

  int reference_capture_observe_ok() {
    Lock guard(mu_);
    auto& alias = guard;
    [&alias] { return alias.owns_lock(); }();
    return x_;
  }

  int reference_capture_other_guard_ok() {
    std::lock_guard<std::mutex> held(mu_);
    Lock other(mu2_);
    auto& alias = other;
    [&alias] { alias.unlock(); }();
    return x_;
  }

  int init_reference_field_capture_bad() {
    Holder holder{Lock(mu_)};
    [&alias = holder.lock] { alias.unlock(); }();
    return x_;
  }

  int reference_field_capture_bad() {
    Holder holder{Lock(mu_)};
    auto& alias = holder.lock;
    [&alias] { alias.unlock(); }();
    return x_;
  }

  int reference_field_capture_observe_ok() {
    Holder holder{Lock(mu_)};
    auto& alias = holder.lock;
    [&alias] { return alias.owns_lock(); }();
    return x_;
  }

  int reference_to_reference_capture_bad() {
    Lock guard(mu_);
    auto& first = guard;
    auto& second = first;
    [&second] { second.unlock(); }();
    return x_;
  }

  int reference_unlock_bad() {
    Lock guard(mu_);
    auto& alias = guard;
    alias.unlock();
    return x_;
  }

  int pointer_unlock_bad() {
    Lock guard(mu_);
    auto* pointer = &guard;
    pointer->unlock();
    return x_;
  }

  int pointer_capture_bad() {
    Lock guard(mu_);
    auto* pointer = &guard;
    [pointer] { pointer->unlock(); }();
    return x_;
  }

  int pointer_capture_other_guard_ok() {
    std::lock_guard<std::mutex> held(mu_);
    Lock other(mu2_);
    auto* pointer = &other;
    [pointer] { pointer->unlock(); }();
    return x_;
  }

 private:
  std::mutex mu_, mu2_;
  int x_;
};

// a closure called by a callee counts its guards like any other lock
class ForwardedClosures {
 public:
  void write(int n) {
    std::lock_guard<std::mutex> g(mu_);
    x_ = n;
  }

  int forwarded_unlock_by_ref_bad() {
    Lock guard(mu_);
    auto unlock = [&guard] { guard.unlock(); };
    call_by_ref(unlock);
    return x_;
  }

  int forwarded_unlock_through_copy_bad() {
    Lock guard(mu_);
    call_through_copy([&guard] { guard.unlock(); });
    return x_;
  }

  int forwarded_observe_ok() {
    Lock guard(mu_);
    call([&guard] { return guard.owns_lock(); });
    return x_;
  }

  int forwarded_lock_ok() {
    Lock guard(mu_, std::defer_lock);
    call([&guard] { guard.lock(); });
    return x_;
  }

  int forwarded_to_lambda_bad() {
    Lock guard(mu_);
    auto unlock = [&guard] { guard.unlock(); };
    [&unlock] { unlock(); }();
    return x_;
  }

  int forwarded_member_unlock_bad() {
    member_.lock();
    call([this] { member_.unlock(); });
    return x_;
  }

  int forwarded_member_observe_ok() {
    member_.lock();
    call([this] { return member_.owns_lock(); });
    int value = x_;
    member_.unlock();
    return value;
  }

  int forwarded_moved_guard_bad() {
    Lock guard(mu_);
    call([moved = std::move(guard)]() mutable { moved.unlock(); });
    return x_;
  }

  int moved_guard_kept_ok() {
    Lock guard(mu_);
    auto observe = [moved = std::move(guard)]() mutable {
      return moved.owns_lock();
    };
    observe();
    return x_;
  }

 private:
  std::mutex mu_, mu2_;
  Lock member_{mu2_, std::defer_lock};
  int x_;
};

// guards one call binds to the same object are counted like any other lock on
// each path
class AliasedAcrossPaths {
 public:
  void write(int n) {
    std::lock_guard<std::mutex> g(mu_);
    x_ = n;
  }

  int unlock_either_then_local_bad(bool c) {
    Lock guard(mu_);
    [&guard, c](Lock& alias) {
      if (c) {
        guard.unlock();
      } else {
        alias.unlock();
      }
      Lock local;
    }(guard);
    return x_;
  }

  int FP_lock_either_then_local_ok(bool c) {
    Lock guard(mu_, std::defer_lock);
    [&guard, c](Lock& alias) {
      if (c) {
        guard.lock();
      } else {
        alias.lock();
      }
      Lock local;
    }(guard);
    return x_;
  }

  int unlock_either_then_reset_other_bad(bool c) {
    Lock guard(mu_);
    Lock other;
    [&guard, c](Lock& alias, Lock& out) {
      if (c) {
        guard.unlock();
      } else {
        alias.unlock();
      }
      out = Lock{};
    }(guard, other);
    return x_;
  }

  int FP_lock_either_then_reset_other_ok(bool c) {
    Lock guard(mu_, std::defer_lock);
    Lock other;
    [&guard, c](Lock& alias, Lock& out) {
      if (c) {
        guard.lock();
      } else {
        alias.lock();
      }
      out = Lock{};
    }(guard, other);
    return x_;
  }

  int move_after_unlock_bad() {
    Lock guard(mu_), dest;
    [&guard](Lock& alias, Lock& out) {
      guard.unlock();
      out = std::move(alias);
    }(guard, dest);
    return x_;
  }

  int move_after_lock_ok() {
    Lock guard(mu_, std::defer_lock), dest;
    [&guard](Lock& alias, Lock& out) {
      guard.lock();
      out = std::move(alias);
    }(guard, dest);
    return x_;
  }

  int FN_move_into_local_after_unlock_bad() {
    Lock guard(mu_);
    return [&guard](Lock& alias, AliasedAcrossPaths& self) {
      guard.unlock();
      Lock dest(std::move(alias));
      return self.x_;
    }(guard, *this);
  }

  int move_into_local_after_lock_ok() {
    Lock guard(mu_, std::defer_lock);
    return [&guard](Lock& alias, AliasedAcrossPaths& self) {
      guard.lock();
      Lock dest(std::move(alias));
      return self.x_;
    }(guard, *this);
  }

 private:
  std::mutex mu_;
  int x_;
};

// a closure from elsewhere counts its guards like any other lock
class UnknownClosures {
 public:
  void write(int n) {
    std::lock_guard<std::mutex> g(mu_);
    x_ = n;
  }

  static auto reader(Lock& guard) {
    return [&guard](UnknownClosures& self) {
      guard.lock();
      int value = self.x_;
      guard.unlock();
      return value;
    };
  }

  static auto unlocked_reader(Lock& guard) {
    return [&guard](UnknownClosures& self) {
      guard.lock();
      guard.unlock();
      return self.x_;
    };
  }

  int returned_reader_ok() {
    Lock guard(mu_, std::defer_lock);
    return reader(guard)(*this);
  }

  int returned_unlocked_reader_bad() {
    Lock guard(mu_, std::defer_lock);
    return unlocked_reader(guard)(*this);
  }

  int stored_reader_ok() {
    Lock guard(mu_, std::defer_lock);
    auto read = reader(guard);
    struct Holder {
      decltype(read) read;
    };
    Holder holder{read};
    return holder.read(*this);
  }

 private:
  std::mutex mu_;
  int x_;
};

// a guard reached through a pointer, a copied capture or a moved closure is
// counted like any other lock
class PointerValues {
 public:
  void write(int n) {
    std::lock_guard<std::mutex> g(mu_);
    x_ = n;
  }

  int pointer_rebound_in_lambda_bad() {
    Lock guard(mu_, std::defer_lock), other(mu2_, std::defer_lock);
    auto* pointer = &guard;
    auto lock_target = [pointer](Lock& target) mutable {
      pointer = &target;
      pointer->lock();
      target.unlock();
    };
    lock_target(other);
    return x_;
  }

  int pointer_rebound_after_capture_bad() {
    Lock guard(mu_), other(mu2_, std::defer_lock);
    auto* pointer = &guard;
    auto unlock = [pointer] { pointer->unlock(); };
    pointer = &other;
    unlock();
    return x_;
  }

  int pointer_copy_survives_rebinding_bad() {
    Lock guard(mu_), other(mu2_, std::defer_lock);
    auto* pointer = &guard;
    auto* copy = pointer;
    pointer = &other;
    copy->unlock();
    return x_;
  }

  int pointer_parameter_rebound_bad(Lock* pointer, Lock* other) {
    pointer = other;
    pointer->lock();
    other->unlock();
    return x_;
  }

  struct Box {
    Lock* pointer;
  };

  int copied_box_unlock_bad() {
    Lock guard(mu_);
    Box box{&guard};
    [box] { box.pointer->unlock(); }();
    return x_;
  }

  int copied_box_observe_ok() {
    Lock guard(mu_);
    Box box{&guard};
    [box] { return box.pointer->owns_lock(); }();
    return x_;
  }

  int copied_box_rebound_to_other_ok() {
    Lock guard(mu_), other(mu2_);
    Box box{&guard};
    [box, &other]() mutable {
      box.pointer = &other;
      box.pointer->unlock();
    }();
    return x_;
  }

  int FN_moved_into_closure_then_unlocked_bad() {
    Lock guard(mu_);
    auto unlock = [moved = std::move(guard)]() mutable { moved.unlock(); };
    auto moved_closure = std::move(unlock);
    moved_closure();
    return x_;
  }

 private:
  std::mutex mu_, mu2_;
  int x_;
};

[[noreturn]] void check_failed();

// a closure built and called here binds each capture by reference to the
// guard it names, which keeps its ownership: counted like any other lock, the
// relocked guard below would still look held after its scope, and the other
// guard's failed query would look like a release
class BoundClosures {
 public:
  void write(int n) {
    std::lock_guard<std::mutex> g(mu_);
    x_ = n;
  }

  int relocked_then_queried_after_scope_bad() {
    {
      Lock guard(mu_);
      [&guard] { guard.unlock(); }();
      guard.lock();
      if (!guard.owns_lock()) {
        check_failed();
      }
    }
    return x_;
  }

  int nested_relocked_then_queried_after_scope_bad() {
    {
      Lock guard(mu_);
      [&guard] { [&guard] { guard.unlock(); }(); }();
      guard.lock();
      if (!guard.owns_lock()) {
        check_failed();
      }
    }
    return x_;
  }

  int stored_relocked_then_queried_after_scope_bad() {
    {
      Lock guard(mu_);
      auto unlock = [&guard] { guard.unlock(); };
      unlock();
      guard.lock();
      if (!guard.owns_lock()) {
        check_failed();
      }
    }
    return x_;
  }

  int formal_capture_then_queried_after_scope_bad() {
    {
      Lock guard(mu_);
      unlock_through_capture(guard);
      guard.lock();
      if (!guard.owns_lock()) {
        check_failed();
      }
    }
    return x_;
  }

  // a closure copying [this] leaves the guards of the enclosing method tracked
  int this_capture_then_queried_after_scope_bad() {
    {
      Lock guard(mu_);
      [this] { return x_ > 0; }();
      if (!guard.owns_lock()) {
        check_failed();
      }
    }
    return x_;
  }

  // a closure copying a pointer formal leaves it naming what the caller passed
  int pointer_copy_then_queried_after_scope_bad(Lock* other) {
    {
      Lock guard(mu_);
      [other] { return other != nullptr; }();
      if (!guard.owns_lock()) {
        check_failed();
      }
    }
    return x_;
  }

  // a closure may rebind a pointer formal it captures by reference
  int FN_pointer_reference_capture_then_queried_after_scope_bad(Lock* other) {
    {
      Lock guard(mu_);
      [&other] { return other != nullptr; }();
      if (!guard.owns_lock()) {
        check_failed();
      }
    }
    return x_;
  }

  int other_guard_released_then_queried_ok() {
    Lock guard(mu_);
    Lock other(mu2_, std::defer_lock);
    [&other] {
      other.lock();
      other.unlock();
    }();
    return !other.owns_lock() ? x_ : 0;
  }

  int held_guard_released_then_queried_ok() {
    Lock guard(mu_);
    Holder holder{Lock(mu2_, std::defer_lock)};
    [&holder] {
      holder.lock.lock();
      holder.lock.unlock();
    }();
    return !holder.lock.owns_lock() ? x_ : 0;
  }

 private:
  static void unlock_through_capture(Lock& guard) {
    [&guard] { guard.unlock(); }();
  }

  std::mutex mu_, mu2_;
  int x_;
};

} // namespace lambda_guard_bindings
