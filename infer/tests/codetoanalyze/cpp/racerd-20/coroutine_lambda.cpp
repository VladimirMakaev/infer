/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// a call to a coroutine lambda only creates the coroutine: its body runs when
// the coroutine is resumed, so it is not applied to `this` at the call;
// read_direct_bad and read_plain_lambda_bad are the controls

#include <coroutine>
#include <mutex>

namespace coroutine_lambda {

struct Task {
  struct promise_type {
    int value;
    Task get_return_object() {
      return Task{std::coroutine_handle<promise_type>::from_promise(*this)};
    }
    std::suspend_always initial_suspend() noexcept { return {}; }
    std::suspend_always final_suspend() noexcept { return {}; }
    void return_value(int v) noexcept { value = v; }
    void unhandled_exception() noexcept {}
  };

  std::coroutine_handle<promise_type> handle;

  ~Task() { handle.destroy(); }

  int run() {
    handle.resume();
    return handle.promise().value;
  }
};

class Counter {
 public:
  void set(int v) {
    std::lock_guard<std::mutex> guard(mu_);
    value_ = v;
  }

  int read_direct_bad() { return value_; }

  int read_plain_lambda_bad() {
    return [this] { return value_; }();
  }

  int read_resumed_under_lock_ok() {
    auto read = [this]() -> Task { co_return value_; };
    auto task = read();
    std::lock_guard<std::mutex> guard(mu_);
    return task.run();
  }

  int read_after_resume_bad() {
    auto read = [this]() -> Task { co_return value_; };
    auto task = read();
    int value;
    {
      std::lock_guard<std::mutex> guard(mu_);
      value = task.run();
    }
    return value + value_;
  }

  // the body runs unlocked in run(), which RacerD does not connect to it
  int FN_read_resumed_unlocked_bad() {
    auto read = [this]() -> Task { co_return value_; };
    auto task = read();
    return task.run();
  }

 private:
  std::mutex mu_;
  int value_ = 0;
};

} // namespace coroutine_lambda
