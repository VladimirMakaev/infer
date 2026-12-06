/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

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

// Known false negative. A method of the SAME class defined in another translation unit breaks
// the "my callers hold the lock" contract just as a derived one does, but only callers in the
// helper's own file are checked, so the helper is credited by its locked caller here and the
// unlocked caller over there is never seen.
class SameClass {
 public:
  void set(int x);
  void set_unlocked(int x); // defined in protected_cross_tu_same_class.cpp, takes no lock

 protected:
  void FN_set_locked_bad(int x);

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// Known false negative, the same as SameClass for a chain: the only call site of FN_outer_bad
// here holds the lock, and FN_inner_bad is reached only from FN_outer_bad. The unlocked caller in
// the other translation unit breaks the top of the chain, but it is not seen, so both stay
// credited.
class ChainedSameClass {
 public:
  void set(int x);
  void set_unlocked(int x); // defined in protected_cross_tu_same_class.cpp, takes no lock

 protected:
  void FN_outer_bad(int x);
  void FN_inner_bad(int x);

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
// callers in the helper's own file are checked, so the helper has no caller at all, is never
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

} // namespace protected_cross_tu
