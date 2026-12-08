/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <coroutine>
#include <cstddef>
#include <exception>
#include <map>
#include <optional>
#include <string>
#include <vector>

// Research probe (C++20), companion of unnecessary_copy_required.cpp: a source read again after a
// suspension point of a coroutine, and an entry of a memo map captured by reference. *_ok copies
// are required (a report is a false positive); *_bad copies are true-positive controls.

namespace unnecessary_copy_required_coro {

struct Task {
  struct promise_type {
    Task get_return_object() { return Task{}; }
    std::suspend_never initial_suspend() noexcept { return {}; }
    std::suspend_never final_suspend() noexcept { return {}; }
    void return_void() {}
    void unhandled_exception() { std::terminate(); }
  };
};

struct Awaitable {
  bool await_ready() noexcept { return false; }
  void await_suspend(std::coroutine_handle<>) noexcept {}
  int await_resume() noexcept { return 0; }
};

Awaitable fetch(std::string key);
void consume_text(std::string s);
std::string make_text();

Task parameter_read_after_await_first_ok_last_bad(std::string key) {
  co_await fetch(key);
  consume_text(key);
}

Task local_read_after_await_first_ok_last_bad() {
  std::string key = make_text();
  co_await fetch(key);
  consume_text(key);
}

Task local_not_read_after_await_bad() {
  std::string key = make_text();
  co_await fetch(key);
}

void plain_function_first_ok_last_bad() {
  std::string key = make_text();
  fetch(key);
  consume_text(key);
}

std::size_t memo_entry_copied_out_ok(const std::vector<std::string>& paths) {
  std::map<std::string, std::optional<std::string>> memo;
  const auto text_of = [&](const std::string& path) -> std::string {
    auto [entry, added] = memo.try_emplace(path);
    if (added) {
      entry->second = make_text();
    }
    return entry->second.has_value() ? std::string(*entry->second) : std::string();
  };
  std::size_t total = 0;
  for (const auto& p : paths) {
    total += text_of(p).size();
  }
  return total;
}

} // namespace unnecessary_copy_required_coro
