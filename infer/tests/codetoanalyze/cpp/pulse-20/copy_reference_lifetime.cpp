/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "../pulse/copy_reference_retention.h"
#include <algorithm>
#include <coroutine>
#include <utility>

namespace copy_reference_retention {
namespace copy_lifetime_control {

int observed_item_value;

struct Deferred {
  struct promise_type;
  using Handle = std::coroutine_handle<promise_type>;
  Handle handle;

  explicit Deferred(Handle handle) : handle(handle) {}
  Deferred(Deferred&& other) : handle(std::exchange(other.handle, {})) {}
  ~Deferred() {
    if (handle) {
      handle.destroy();
    }
  }

  struct promise_type {
    Deferred get_return_object() { return Deferred{Handle::from_promise(*this)}; }
    std::suspend_always initial_suspend() noexcept { return {}; }
    std::suspend_always final_suspend() noexcept { return {}; }
    void return_void() {}
    void unhandled_exception() {}
  };
};

Deferred read_items_later_by_value(Items items) {
  co_await std::suspend_always{};
  std::for_each(items.begin(), items.end(), [](const auto& item) {
    observed_item_value += item->value;
  });
}

Deferred coroutine_parameter_copy_needed_ok() {
  Items items{std::make_shared<Element>()};
  items.front()->value = 7;
  return read_items_later_by_value(items);
}

void resume_after_local_dies_ok() {
  auto deferred = coroutine_parameter_copy_needed_ok();
  deferred.handle.resume();
  deferred.handle.resume();
}

} // namespace copy_lifetime_control
} // namespace copy_reference_retention
