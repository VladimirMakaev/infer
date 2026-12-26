/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <chrono>
#include <optional>

// In C++20 the window test below goes through the library's operator<=> and the comparison of its
// ordering with 0: skipped calls on objects that hold only numbers, like the subtraction.
namespace numeric_value_call {

using Time = std::chrono::steady_clock::time_point;
constexpr auto kWindow = std::chrono::milliseconds(300);

struct Target {
  int id = 0;
};

struct Tap {
  Target target;
  Time seenAt;
};

class Holder {
 public:
  const Target* pick(Time now) const noexcept {
    if (target_) {
      return &*target_;
    }
    return tap_ && now - tap_->seenAt < kWindow ? &tap_->target : nullptr;
  }

  std::optional<Tap> tap_;
  std::optional<Target> target_;
};

int repeat_after_check_ok(Holder& h, Time now) {
  if (h.target_) {
    return -1;
  }
  if (!h.pick(now)) {
    return 0;
  }
  return h.pick(now)->id;
}

int repeat_after_reset_bad(Holder& h, Time now) {
  if (h.target_) {
    return -1;
  }
  if (!h.pick(now)) {
    return 0;
  }
  h.target_.reset();
  h.tap_.reset();
  return h.pick(now)->id;
}

int same_window_test_twice_ok(Time now, Time seen) {
  int* p = nullptr;
  if (!(now - seen < kWindow)) {
    return 0;
  }
  if (!(now - seen < kWindow)) {
    return *p;
  }
  return 1;
}

int other_time_test_bad(Time now, Time other, Time seen) {
  int* p = nullptr;
  if (!(now - seen < kWindow)) {
    return 0;
  }
  if (!(other - seen < kWindow)) {
    return *p;
  }
  return 1;
}

} // namespace numeric_value_call
