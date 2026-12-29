/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <condition_variable>
#include <mutex>

namespace condition_variable_wait {

// A wait releases only its own lock and re-acquires it on wake-up, while every
// other lock the thread holds stays held.
class WaitHoldingOtherLock {
 public:
  void notify_in_order() {
    std::lock_guard<std::mutex> a(a_);
    std::lock_guard<std::mutex> b(b_);
    ready_ = true;
    cv_.notify_all();
  }

  // Known false negative: the predicate wait re-acquires a_ while b_ is held,
  // the reverse of notify_in_order's order, so a thread that takes a_ during
  // the wait then blocks on b_ and the waiter blocks on a_. With the library
  // headers the wait's body is not analysed and Starvation misses the
  // re-acquisition.
  void FN_waiter_holding_other_lock_bad() {
    std::unique_lock<std::mutex> a(a_);
    std::lock_guard<std::mutex> b(b_);
    cv_.wait(a, [this] { return ready_; });
  }

  // Known false negative: the same with condition_variable_any's predicate
  // wait, missed for the same reason.
  void FN_waiter_any_holding_other_lock_bad() {
    std::unique_lock<std::mutex> a(a_);
    std::lock_guard<std::mutex> b(b_);
    cva_.wait(a, [this] { return ready_; });
  }

  // The wait is over before b_ is taken, so nothing else is held when a_ is
  // re-acquired.
  void waiter_releases_first_ok() {
    std::unique_lock<std::mutex> a(a_);
    cv_.wait(a, [this] { return ready_; });
    std::lock_guard<std::mutex> b(b_);
  }

  // control, on locks no wait uses: the checker reports an explicit inversion
  void control_in_order_bad() {
    std::lock_guard<std::mutex> c(c_);
    std::lock_guard<std::mutex> d(d_);
  }

  void control_inversion_bad() {
    std::lock_guard<std::mutex> d(d_);
    std::lock_guard<std::mutex> c(c_);
  }

 private:
  std::mutex a_, b_, c_, d_;
  std::condition_variable cv_;
  std::condition_variable_any cva_;
  bool ready_ = false;
};

} // namespace condition_variable_wait
