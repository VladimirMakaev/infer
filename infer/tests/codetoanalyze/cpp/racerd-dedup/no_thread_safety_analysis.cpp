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

  int get_direct_no_analysis_ok() NO_THREAD_SAFETY_ANALYSIS { return value_; }

  // the attribute is not inherited by callers
  int get_bad(bool direct) {
    held_.lock();
    return get_no_analysis_bad(direct);
  }

  // callers hold held_, which each branch releases, so the callee races and
  // the method keeps its warning
  int get_no_analysis_bad(bool direct) NO_THREAD_SAFETY_ANALYSIS {
    if (direct) {
      int v = value_;
      held_.unlock();
      return v;
    }
    return read_releasing();
  }

  // spin_ protects the read of the callee, but RacerD does not model it, so
  // the callee may race as far as it can tell
  int FP_get_spin_no_analysis_ok(bool direct) NO_THREAD_SAFETY_ANALYSIS {
    if (direct) {
      int v = value_;
      held_.unlock();
      return v;
    }
    spin_.enter();
    int v = read_releasing();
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

} // namespace no_thread_safety_analysis
