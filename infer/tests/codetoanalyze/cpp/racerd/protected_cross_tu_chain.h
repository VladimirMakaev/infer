/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

#include <mutex>

// Callers of a protected helper that live in another translation unit and reach it through a
// protected or private method of the class. Each helper is defined, and called with the lock
// held, in protected_cross_tu_chain_base.cpp; protected_cross_tu_chain_callers.cpp holds the
// other callers. Only callers in the helper's own file are checked for the lock, so an unlocked
// path from the other file is not seen (FN_).
namespace protected_cross_tu_chain {

[[noreturn]] void die();

// Stands for a condition-variable wait: it checks that the guard owns its lock.
inline void wait_like(std::unique_lock<std::mutex>& lock) {
  if (!lock.owns_lock()) {
    die();
  }
}

// Known false negative: a public method in the other file reaches the helper without the lock,
// through a protected method of the class.
class ProtectedChainUnlocked {
 public:
  void set(int x);
  void set_unlocked(int x);

 protected:
  void middle(int x);
  void FN_helper_bad(int x);

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// Known false negative: the same through a private method of the class.
class PrivateChainUnlocked {
 public:
  void set(int x);
  void set_unlocked(int x);

 protected:
  void FN_helper_bad(int x);

 private:
  void via(int x);

  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// The protected method in the other file is called only from a caller here that holds the lock,
// so every path to the helper holds it. Must stay silent.
class ProtectedChainLocked {
 public:
  void set(int x);
  void set_via_middle(int x);

 protected:
  void middle(int x);
  void helper_ok(int x);

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// Known false negative: a public method in the other file calls the helper after a waited
// guard's scope. owns_lock() is counted as one more acquisition, so the lock still looks held
// after the guard has released it, and the call looks protected.
class PhantomLocked {
 public:
  void set(int x);
  void poll(int x);

 protected:
  void FN_helper_bad(int x);

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// Control: a derived class in the other file calls the helper without the lock, which is
// reported on the helper.
class DerivedBase {
 public:
  void set(int x);

 protected:
  void helper_bad(int x);

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

class Derived : public DerivedBase {
 public:
  void set_unlocked(int x);
};

} // namespace protected_cross_tu_chain
