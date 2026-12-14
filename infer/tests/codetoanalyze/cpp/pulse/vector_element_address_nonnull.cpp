/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <functional>
#include <memory>
#include <utility>
#include <vector>

namespace vector_element_address_nonnull {

// Destroying a vector destroys its elements, which live in its storage, so
// their addresses are not null. A helper that tests an argument against null,
// then iterates and destroys a vector, must not report a caller's null for
// that argument as dereferenced.

struct Queue {
  std::vector<std::function<void()>> pending_;

  void flush(int* stats) {
    if (stats != nullptr) {
      *stats += 1;
    }
    std::vector<std::function<void()>> ready = std::move(pending_);
    for (auto& f : ready) {
      f();
    }
  }

  void flush_deref(int* stats) {
    *stats += 1;
    std::vector<std::function<void()>> ready = std::move(pending_);
    for (auto& f : ready) {
      f();
    }
  }
};

void flush_null_stats_ok(Queue& q) { q.flush(nullptr); }

void flush_local_stats_ok(Queue& q) {
  int stats = 0;
  q.flush(&stats);
}

// the helper dereferences the null argument whatever the vector holds
void flush_deref_null_bad(Queue& q) { q.flush_deref(nullptr); }

struct Task {
  int id;
  void run() { id++; }
};

struct Runner {
  std::vector<Task> tasks_;

  void drain(int* seen) {
    if (seen != nullptr) {
      *seen = 0;
    }
    std::vector<Task> ready = std::move(tasks_);
    for (auto& t : ready) {
      t.run();
    }
  }
};

void drain_null_seen_ok(Runner& r) { r.drain(nullptr); }

// The null comes from a default-constructed shared_ptr inside a by-value
// argument, as in a promise that stores its result and runs its callbacks.

template <typename T>
struct Promise;

struct Result {
  Result() = default;
  explicit Result(int code) : code_(code) {}
  int code_ = 0;
  std::shared_ptr<Promise<Result>> next_;
};

template <typename T>
struct Promise {
  void resolve(T result) {
    std::vector<std::function<void(T&)>> callbacks;
    result_ = result;
    resolved_ = true;
    callbacks = std::move(callbacks_);
    for (auto& f : callbacks) {
      f(result_);
    }
  }

  T result_;
  bool resolved_ = false;
  std::vector<std::function<void(T&)>> callbacks_;
};

void resolve_ok(Promise<Result>& p) { p.resolve(Result(1)); }

void resolve_all_ok(std::vector<std::shared_ptr<Promise<Result>>>& waiting) {
  for (auto& promise : waiting) {
    promise->resolve(Result(1));
  }
}

} // namespace vector_element_address_nonnull
