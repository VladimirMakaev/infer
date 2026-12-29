/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <coroutine>
#include <optional>

namespace optional_nested_await {

bool finished();

enum class Disposition { NotSent, Reloaded };

struct Ended {
  int reloaded = 0;
};

// Part A: an optional nested in the value of another optional, copied out of a producer that sets
// Reloaded only together with every level

struct Run {
  std::optional<Ended> ended;
};
struct Recorded {
  std::optional<Run> refresh;
};
struct End {
  std::optional<Recorded> refresh;
  Disposition disposition = Disposition::NotSent;
};

// non-null exactly when every level is engaged
const Ended* endOf(const std::optional<Recorded>& recorded) {
  if (!recorded.has_value() || !recorded->refresh.has_value() ||
      !recorded->refresh->ended.has_value()) {
    return nullptr;
  }
  return &*recorded->refresh->ended;
}

End ended() {
  End end;
  if (finished()) {
    end.refresh = Recorded{Run{Ended{1}}};
    end.disposition = Disposition::Reloaded;
  }
  return end;
}

// FP: copying a [std::optional] into another one does not copy the state of the optional nested in
// its value, so the inner levels may look empty although the producer engaged them
int FP_reloaded_nested_ok() {
  const End end = ended();
  if (end.disposition == Disposition::Reloaded) {
    return endOf(end.refresh)->reloaded;
  }
  return 0;
}

int checked_nested_ok() {
  const End end = ended();
  if (const Ended* e = endOf(end.refresh)) {
    return e->reloaded;
  }
  return 0;
}

int not_reloaded_nested_bad() {
  const End end = ended();
  if (end.disposition != Disposition::Reloaded) {
    return endOf(end.refresh)->reloaded;
  }
  return 0;
}

// Part B: one level, which a copy keeps, awaited from a coroutine

template <typename T>
struct Task {
  struct promise_type;
  using Handle = std::coroutine_handle<promise_type>;
  struct promise_type {
    T result;
    Task get_return_object() { return Task{Handle::from_promise(*this)}; }
    std::suspend_never initial_suspend() { return {}; }
    std::suspend_always final_suspend() noexcept { return {}; }
    void return_value(T value) { result = value; }
    void unhandled_exception() {}
  };
  Handle handle;
  explicit Task(Handle value) : handle(value) {}
  bool await_ready() const { return true; }
  void await_suspend(std::coroutine_handle<>) const {}
  T await_resume() const { return handle.promise().result; }
};

struct Flat {
  std::optional<Ended> ended;
  Disposition disposition = Disposition::NotSent;
};

const Ended* endOf(const std::optional<Ended>& ended) {
  return ended.has_value() ? &*ended : nullptr;
}

Flat flat() {
  Flat end;
  if (finished()) {
    end.ended = Ended{1};
    end.disposition = Disposition::Reloaded;
  }
  return end;
}

Task<Flat> flat_coroutine() { co_return flat(); }

int reloaded_flat_ok() {
  const Flat end = flat();
  if (end.disposition == Disposition::Reloaded) {
    return endOf(end.ended)->reloaded;
  }
  return 0;
}

// FP: [co_await] is an unknown call, so the awaited value is fresh and the correlation the
// coroutine's result carries is lost
Task<int> FP_reloaded_flat_after_await_ok() {
  const Flat end = co_await flat_coroutine();
  if (end.disposition == Disposition::Reloaded) {
    co_return endOf(end.ended)->reloaded;
  }
  co_return 0;
}

Task<int> checked_flat_after_await_ok() {
  const Flat end = co_await flat_coroutine();
  if (const Ended* e = endOf(end.ended)) {
    co_return e->reloaded;
  }
  co_return 0;
}

Task<int> not_reloaded_flat_after_await_bad() {
  const Flat end = co_await flat_coroutine();
  if (end.disposition != Disposition::Reloaded) {
    co_return endOf(end.ended)->reloaded;
  }
  co_return 0;
}

} // namespace optional_nested_await
