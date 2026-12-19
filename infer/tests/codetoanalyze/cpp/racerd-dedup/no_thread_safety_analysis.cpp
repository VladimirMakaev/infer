/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <atomic>
#include <mutex>

#define NO_THREAD_SAFETY_ANALYSIS __attribute__((no_thread_safety_analysis))

namespace no_thread_safety_analysis {

// a lock that RacerD does not model
class Spin {
 public:
  void enter() {
    while (flag_.test_and_set(std::memory_order_acquire)) {
    }
  }

  void leave() { flag_.clear(std::memory_order_release); }

 private:
  std::atomic_flag flag_ = ATOMIC_FLAG_INIT;
};

class MixedBranches {
 public:
  void set_ok(int v) {
    spin_.enter();
    std::lock_guard<std::mutex> lock(mu_);
    value_ = v;
    spin_.leave();
  }

  // the body is the only access, and spin_ protects it
  int get_direct_no_analysis_ok() NO_THREAD_SAFETY_ANALYSIS {
    spin_.enter();
    int v = value_;
    spin_.leave();
    return v;
  }

  // the attribute is not inherited by callers
  int get_bad(bool direct) {
    held_.lock();
    return get_no_analysis_bad(direct);
  }

  // callers hold held_, which each branch releases, so both reads race
  int get_no_analysis_bad(bool direct) NO_THREAD_SAFETY_ANALYSIS {
    if (direct) {
      int v = value_;
      held_.unlock();
      return v;
    }
    return read_releasing();
  }

  // spin_ protects both reads, but a callee also accesses value_, and RacerD
  // cannot tell whether that access races, so the method keeps its warning
  int FP_get_spin_no_analysis_ok(bool direct) NO_THREAD_SAFETY_ANALYSIS {
    spin_.enter();
    int v = direct ? value_ : read();
    spin_.leave();
    return v;
  }

  // a callee that makes the same access as the body keeps the warning too
  int direct_then_helper_no_analysis_bad() NO_THREAD_SAFETY_ANALYSIS {
    int direct = value_;
    return direct + read();
  }

 private:
  int read_releasing() {
    held_.unlock();
    return value_;
  }

  int read() { return value_; }

  int value_ = 0;
  Spin spin_;
  std::mutex mu_;
  std::mutex held_;
};

// whatever lock the callee holds: here one that the writer does not take
class WrongMutex {
 public:
  void set_ok(int v) {
    std::lock_guard<std::mutex> lock(write_mu_);
    value_ = v;
  }

  int read_no_analysis_bad(bool helper) NO_THREAD_SAFETY_ANALYSIS {
    if (helper) {
      return read_under_wrong_mutex();
    }
    return value_;
  }

 private:
  int read_under_wrong_mutex() {
    std::lock_guard<std::mutex> lock(read_mu_);
    return value_;
  }

  std::mutex write_mu_;
  std::mutex read_mu_;
  int value_ = 0;
};

// or the writer's lock on one branch only
class ConditionallyHeldMutex {
 public:
  void set_ok(int v) {
    std::lock_guard<std::mutex> lock(mu_);
    value_ = v;
  }

  int read_no_analysis_bad(bool direct, bool take_lock)
      NO_THREAD_SAFETY_ANALYSIS {
    if (direct) {
      return value_;
    }
    if (take_lock) {
      mu_.lock();
    }
    int result = read();
    if (take_lock) {
      mu_.unlock();
    }
    return result;
  }

 private:
  int read() { return value_; }

  std::mutex mu_;
  int value_ = 0;
};

// or a callee that may access value_ through a reference, or through this
class Reachable {
 public:
  void set_ok(int v) {
    std::lock_guard<std::mutex> lock(mu_);
    value_ = v;
  }

  int reference_no_analysis_bad() NO_THREAD_SAFETY_ANALYSIS {
    int indirect = read_reference(value_);
    return indirect + value_;
  }

  int lambda_this_no_analysis_bad() NO_THREAD_SAFETY_ANALYSIS {
    int indirect = [this] { return value_; }();
    return indirect + value_;
  }

 private:
  static int read_reference(const int& value) { return value; }

  std::mutex mu_;
  int value_ = 0;
};

} // namespace no_thread_safety_analysis
