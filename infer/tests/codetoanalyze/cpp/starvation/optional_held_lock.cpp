/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A helper takes the caller's guard as an optional and locks the mutex itself
// only when no guard is passed. A caller that holds the lock passes its guard,
// so the mutex is taken once; a caller that holds the lock and passes no guard
// takes it twice. Each class has its own mutex because only one self deadlock
// on the same lock is reported per class.

#include <functional>
#include <mutex>
#include <optional>

namespace optional_held_lock {

using HeldLock =
    std::optional<std::reference_wrapper<std::unique_lock<std::mutex>>>;

class PassesGuard {
 public:
  int set_passing_held_lock_ok() {
    std::unique_lock<std::mutex> lock(mutex_);
    set_value(1, std::ref(lock));
    return value_;
  }

  int set_passing_named_held_lock_ok() {
    std::unique_lock<std::mutex> lock(mutex_);
    HeldLock held = std::ref(lock);
    set_value(2, held);
    return value_;
  }

  void set_without_lock_ok() { set_value(3, std::nullopt); }

 private:
  void set_value(int v, HeldLock held) {
    if (!held.has_value()) {
      std::lock_guard<std::mutex> guard(mutex_);
      value_ = v;
      return;
    }
    value_ = v;
  }

  std::mutex mutex_;
  int value_ = 0;
};

class DropsGuard {
 public:
  int set_holding_lock_without_passing_it_bad() {
    std::unique_lock<std::mutex> lock(mutex_);
    set_value(4, std::nullopt);
    return value_;
  }

 private:
  void set_value(int v, HeldLock held) {
    if (!held.has_value()) {
      std::lock_guard<std::mutex> guard(mutex_);
      value_ = v;
      return;
    }
    value_ = v;
  }

  std::mutex mutex_;
  int value_ = 0;
};

class EmptiesGuardBeforeCall {
 public:
  int set_passing_emptied_guard_bad() {
    std::unique_lock<std::mutex> lock(mutex_);
    HeldLock held = std::ref(lock);
    held.reset();
    set_value(5, held);
    return value_;
  }

 private:
  void set_value(int v, HeldLock held) {
    if (!held.has_value()) {
      std::lock_guard<std::mutex> guard(mutex_);
      value_ = v;
      return;
    }
    value_ = v;
  }

  std::mutex mutex_;
  int value_ = 0;
};

// the helper empties its own copy before testing it
class HelperEmptiesGuard {
 public:
  int set_passing_held_lock_bad() {
    std::unique_lock<std::mutex> lock(mutex_);
    set_value(6, std::ref(lock));
    return value_;
  }

 private:
  void set_value(int v, HeldLock held) {
    held.reset();
    if (!held.has_value()) {
      std::lock_guard<std::mutex> guard(mutex_);
      value_ = v;
      return;
    }
    value_ = v;
  }

  std::mutex mutex_;
  int value_ = 0;
};

// Known false positive: a caller forwarding the optional it was given does not
// tell the helper's condition to its own callers.
class ForwardsGuard {
 public:
  int FP_set_through_forwarder_ok() {
    std::unique_lock<std::mutex> lock(mutex_);
    forward(7, std::ref(lock));
    return value_;
  }

 private:
  void forward(int v, HeldLock held) { set_value(v, held); }

  void set_value(int v, HeldLock held) {
    if (!held.has_value()) {
      std::lock_guard<std::mutex> guard(mutex_);
      value_ = v;
      return;
    }
    value_ = v;
  }

  std::mutex mutex_;
  int value_ = 0;
};

// The value's constructor keeps the address of the optional holding it, so the
// optional can be emptied behind the helper's back before it is tested.
struct RegistersOwner;
using RegisteringOptional = std::optional<RegistersOwner>;
RegisteringOptional* registered_owner = nullptr;

struct RegistersOwner {
  explicit RegistersOwner(RegisteringOptional* owner) {
    registered_owner = owner;
  }
};

class EmptiedThroughValueAlias {
 public:
  void set_passing_registered_owner_bad() {
    std::lock_guard<std::mutex> lock(mutex_);
    RegisteringOptional held(std::in_place, &held);
    set_value(held);
  }

 private:
  void set_value(const RegisteringOptional& held) {
    registered_owner->reset();
    if (!held.has_value()) {
      std::lock_guard<std::mutex> guard(mutex_);
    }
  }

  std::mutex mutex_;
};

// The call is virtual: an override may take the lock whatever it is passed.
class VirtualHelper {
 public:
  virtual ~VirtualHelper() = default;

  int set_through_virtual_call_bad() {
    std::unique_lock<std::mutex> lock(mutex_);
    set_value(8, std::ref(lock));
    return value_;
  }

  virtual void set_value(int v, HeldLock held) {
    if (!held.has_value()) {
      std::lock_guard<std::mutex> guard(mutex_);
      value_ = v;
      return;
    }
    value_ = v;
  }

 protected:
  std::mutex mutex_;
  int value_ = 0;
};

class AlwaysLocksHelper : public VirtualHelper {
 public:
  void set_value(int v, HeldLock /* held */) override {
    std::lock_guard<std::mutex> guard(mutex_);
    value_ = v;
  }
};

// The same through a virtual call operator, whose call carries no virtual flag.
std::mutex operator_mutex;

struct LocksWhenEmpty {
  virtual ~LocksWhenEmpty() = default;

  virtual void operator()(HeldLock held) {
    if (!held.has_value()) {
      std::lock_guard<std::mutex> guard(operator_mutex);
    }
  }
};

struct AlwaysLocks : LocksWhenEmpty {
  void operator()(HeldLock /* held */) override {
    std::lock_guard<std::mutex> guard(operator_mutex);
  }
};

class VirtualOperator {
 public:
  void set_through_virtual_operator_bad(LocksWhenEmpty& setter) {
    std::unique_lock<std::mutex> lock(operator_mutex);
    setter(std::ref(lock));
  }
};

// Asking an optional for its value hands out a reference into it, through
// which the optional itself can be reached and emptied.
using IntOptional = std::optional<int>;

IntOptional* optional_holding(int& value) {
  return reinterpret_cast<IntOptional*>(&value);
}

class HelperEmptiesThroughValue {
 public:
  void set_passing_value_bad() {
    std::lock_guard<std::mutex> lock(mutex_);
    set_value(IntOptional{1});
  }

 private:
  void set_value(const IntOptional& held) {
    optional_holding(const_cast<int&>(held.value()))->reset();
    if (!held.has_value()) {
      std::lock_guard<std::mutex> guard(mutex_);
    }
  }

  std::mutex mutex_;
};

class CallerEmptiesThroughValue {
 public:
  void set_passing_emptied_value_bad() {
    std::lock_guard<std::mutex> lock(mutex_);
    IntOptional held{1};
    optional_holding(*held)->reset();
    set_value(held);
  }

 private:
  void set_value(IntOptional held) {
    if (!held.has_value()) {
      std::lock_guard<std::mutex> guard(mutex_);
    }
  }

  std::mutex mutex_;
};

// The argument converts from an empty optional of another type, through its
// base class: the converted optional is empty too.
struct DerivedOptional : std::optional<short> {};

class ConvertsEmptyOptional {
 public:
  void set_converting_empty_optional_bad() {
    std::lock_guard<std::mutex> lock(mutex_);
    set_value(DerivedOptional{});
  }

 private:
  void set_value(IntOptional held) {
    if (!held.has_value()) {
      std::lock_guard<std::mutex> guard(mutex_);
    }
  }

  std::mutex mutex_;
};

// Known false positive: a helper that also uses the guard asks the optional
// for it, and the reference it gets could reach the optional.
class UsesGuard {
 public:
  int FP_set_passing_used_guard_ok() {
    std::unique_lock<std::mutex> lock(mutex_);
    set_value(9, std::ref(lock));
    return value_;
  }

 private:
  void set_value(int v, HeldLock held) {
    if (!held.has_value()) {
      std::lock_guard<std::mutex> guard(mutex_);
      value_ = v;
      return;
    }
    if (held->get().owns_lock()) {
      value_ = v;
    }
  }

  std::mutex mutex_;
  int value_ = 0;
};

} // namespace optional_held_lock
