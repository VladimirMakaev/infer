/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <functional>
#include <memory>

// Known false positive. `dispatch` takes the timer by value on purpose: the
// timer's own callback may drop the manager's last owner (`current_.reset()`),
// and the by-value copy keeps the timer, and the callback being run, alive
// until `dispatch` returns. The advice to take a `const std::shared_ptr&`
// instead would leave `timer->args` reading freed memory. A parameter that is
// only read, with no callback, is still reported; one that is stored is not.

namespace readonly_shared_ptr_param_callback_guard {

struct Timer {
  std::function<void()> callback;
  int args;
};

class Manager {
 public:
  int FP_dispatch_keeps_timer_alive_ok(std::shared_ptr<Timer> timer) {
    timer->callback();
    return timer->args;
  }

  int read_args_bad(std::shared_ptr<Timer> timer) { return timer->args; }

  void store_timer_ok(std::shared_ptr<Timer> timer) {
    current_ = std::move(timer);
  }

 private:
  std::shared_ptr<Timer> current_;
};

} // namespace readonly_shared_ptr_param_callback_guard
