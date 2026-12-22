/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cassert>
#include <cstdint>
#include <utility>

// Minimal folly::ExecutorKeepAlive caricature with the private constructor's
// assertions compiled in: a null executor never gets past the constructor.
namespace folly {

class Executor {
 public:
  virtual ~Executor() = default;
  virtual void run() = 0;
};

template <typename ExecutorT = Executor>
class ExecutorKeepAlive {
 public:
  ExecutorKeepAlive() = default;

  template <typename OtherExecutor>
  /* implicit */ ExecutorKeepAlive(
      ExecutorKeepAlive<OtherExecutor>&& other) noexcept
      : ExecutorKeepAlive(other.get(), other.storage_ & kFlagMask) {
    other.storage_ = 0;
  }

  ExecutorT* get() const {
    return reinterpret_cast<ExecutorT*>(storage_ & kExecutorMask);
  }

  ExecutorT* operator->() const { return get(); }

 private:
  template <typename OtherExecutor>
  friend class ExecutorKeepAlive;

  static constexpr uintptr_t kFlagMask = 3;
  static constexpr uintptr_t kExecutorMask = ~kFlagMask;

  ExecutorKeepAlive(ExecutorT* executor, uintptr_t flags) noexcept
      : storage_(reinterpret_cast<uintptr_t>(executor) | flags) {
    assert(executor);
    assert(!(reinterpret_cast<uintptr_t>(executor) & ~kExecutorMask));
    assert(!(flags & kExecutorMask));
  }

  uintptr_t storage_{0};
};

} // namespace folly

class DerivedExecutor : public folly::Executor {
 public:
  void run() override;
};

// the converting move of an empty token passes a null executor to the
// constructor, whose assertion stops there

void arrow_after_converting_move_of_empty_token_ok() {
  folly::ExecutorKeepAlive<DerivedExecutor> derived;
  folly::ExecutorKeepAlive<> ka(std::move(derived));
  ka->run();
}

void null_dereference_after_converting_move_of_empty_token_ok() {
  folly::ExecutorKeepAlive<DerivedExecutor> derived;
  folly::ExecutorKeepAlive<> ka(std::move(derived));
  int* pointer = nullptr;
  *pointer = 1;
}

void arrow_on_empty_token_bad() {
  folly::ExecutorKeepAlive<> ka;
  ka->run();
}
