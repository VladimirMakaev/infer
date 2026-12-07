/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

#include <functional>
#include <mutex>

namespace protected_cross_tu {

class Base {
 public:
  void set(int x);

 protected:
  void set_locked_bad(int x);

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

class SafeBase {
 public:
  void set(int x);

 protected:
  void set_locked_ok(int x);
  std::mutex mutex_;

 private:
  int x_ = 0;
  int last_ = 0;
};

// A public method of the SAME class defined in another translation unit breaks the "my callers
// hold the lock" contract just as a derived one does: the helper's locked caller here credits it,
// and the unlocked caller over there takes the credit away again.
class SameClass {
 public:
  void set(int x);
  void set_unlocked(int x); // defined in protected_cross_tu_same_class.cpp, takes no lock

 protected:
  void set_locked_bad(int x);

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// The same as SameClass for a chain: the only call site of outer_bad here holds the lock, and
// inner_bad is reached only from outer_bad. The unlocked caller in the other translation unit
// breaks the top of the chain, so both lose their credit.
class ChainedSameClass {
 public:
  void set(int x);
  void set_unlocked(int x); // defined in protected_cross_tu_same_class.cpp, takes no lock

 protected:
  void outer_bad(int x);
  void inner_bad(int x);

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// Controls kept for a caller check across translation units. Two are above under other names:
// SameFileCredited is SafeBase, whose only caller is in this file and holds the lock, and
// BrokenCrossTu is SameClass, whose caller in the other translation unit takes no lock and should
// report.

// CreditedCrossTu: the helper is called with the lock held in this file, so it is credited here.
// It is ALSO called from another translation unit by a protected method that is itself credited,
// middle_ok, whose own caller holds the lock. A check that looked at middle_ok on its own would
// find no lock held and take the helper's credit away, which would be a false positive: whether a
// caller denies credit cannot be decided before that caller's own credit is.
class CreditedCrossTu {
 public:
  void set(int x);
  void set_via_middle(int x);

 protected:
  void middle_ok(int x); // defined in protected_cross_tu_same_class.cpp
  void helper_ok(int x);

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// DeepCreditedCrossTu: the same, with two credited levels in the other translation unit instead
// of one, so the credit has to be carried across twice. This is the arm that rules out looking
// only one level past the file being analysed.
class DeepCreditedCrossTu {
 public:
  void set(int x);
  void set_via_outer(int x);

 protected:
  void outer_ok(int x);  // defined in protected_cross_tu_same_class.cpp
  void middle_ok(int x); // defined in protected_cross_tu_same_class.cpp
  void helper_ok(int x);

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// Known false positive. CreditedOnlyCrossTu: the helper has NO caller in the file that defines
// it, only the credited one in the other translation unit, whose own caller holds the lock. Only
// callers in the helper's own file can credit it, so the helper has no caller at all, is never
// credited, and its accesses are reported.
class CreditedOnlyCrossTu {
 public:
  void set(int x);

 protected:
  void middle_ok(int x); // defined in protected_cross_tu_same_class.cpp
  void FP_helper_ok(int x);

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// ClosedOwner: only the class's own code can create an object (its one constructor is private
// and it has no friend), and the only object, in exercise(), is a local that never leaves it. The
// unlocked poke() in the other translation unit can only run on that local, never at the same
// time as set() on it, so the helper keeps its credit.
class ClosedOwner final {
 public:
  static void exercise(int x);
  void set(int x);
  void poke(int x); // defined in protected_cross_tu_same_class.cpp, takes no lock

 protected:
  void set_locked_ok(int x);

 private:
  ClosedOwner() = default;
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// The same with a public constructor: any code can create an object, share it, and call poke()
// on it while another thread calls set(), so the helper is reported.
class OpenOwner final {
 public:
  OpenOwner() = default;
  void set(int x);
  void poke(int x); // defined in protected_cross_tu_same_class.cpp, takes no lock

 protected:
  void set_locked_bad(int x);

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// Private constructor, but the class hands out one object to all callers.
class EscapingOwner final {
 public:
  static EscapingOwner& shared();
  void set(int x);
  void poke(int x); // defined in protected_cross_tu_same_class.cpp, takes no lock

 protected:
  void set_locked_bad(int x);

 private:
  EscapingOwner() = default;
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

class PublishedOwner;
void publish(PublishedOwner* owner);

// Private constructor, but the class passes its local object to code outside it.
class PublishedOwner final {
 public:
  static void exercise(int x);
  void set(int x);
  void poke(int x); // defined in protected_cross_tu_same_class.cpp, takes no lock

 protected:
  void set_locked_bad(int x);

 private:
  PublishedOwner() = default;
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

class StoredOwner;
extern StoredOwner* last_stored_owner;

// Private constructor, but the class stores an object in a global.
class StoredOwner final {
 public:
  static void exercise(int x);
  void set(int x);
  void poke(int x); // defined in protected_cross_tu_same_class.cpp, takes no lock

 protected:
  void set_locked_bad(int x);

 private:
  StoredOwner() = default;
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

class RegisteredOwner;
struct OwnerRegistry {
  RegisteredOwner* owner;
};
extern OwnerRegistry owner_registry;

// Private constructor, but the class stores an object in a field of a global.
class RegisteredOwner final {
 public:
  static void exercise(int x);
  void set(int x);
  void poke(int x); // defined in protected_cross_tu_same_class.cpp, takes no lock

 protected:
  void set_locked_bad(int x);

 private:
  RegisteredOwner() = default;
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

void run_later(std::function<void()> job);

// Private constructor, but the class hands its local object, captured by a lambda, to code
// outside it.
class CapturedOwner final {
 public:
  static void exercise(int x);
  void set(int x);
  void poke(int x); // defined in protected_cross_tu_same_class.cpp, takes no lock

 protected:
  void set_locked_bad(int x);

 private:
  CapturedOwner() = default;
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

class BefriendedOwner;
BefriendedOwner* make_befriended_owner();

// Private constructor, but a friend outside the class creates objects.
class BefriendedOwner final {
 public:
  void set(int x);
  void poke(int x); // defined in protected_cross_tu_same_class.cpp, takes no lock

 protected:
  void set_locked_bad(int x);

 private:
  friend BefriendedOwner* make_befriended_owner();
  BefriendedOwner() = default;
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

} // namespace protected_cross_tu
