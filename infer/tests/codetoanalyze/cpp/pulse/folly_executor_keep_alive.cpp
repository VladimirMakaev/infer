/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// a release build: the private constructor's assertions compile out
#define NDEBUG

#include <cassert>
#include <cstdint>
#include <memory>
#include <mutex>
#include <utility>

// Minimal folly::ExecutorKeepAlive caricature for testing Pulse models. The
// token keeps the executor pointer and two flag bits in one word: operator bool
// tests the whole word and get() masks the flags off. A token gets an executor
// only from the private (executor, flags) constructor, so get() is that
// executor, which may be null when it comes from the converting move of an
// empty token. get_alias() on an empty token makes a word that is true while
// get() is null.
namespace folly {

class Executor;

namespace detail {
class ExecutorKeepAliveBase {
 public:
  static constexpr uintptr_t kDummyFlag = uintptr_t(1) << 0;
  static constexpr uintptr_t kAliasFlag = uintptr_t(1) << 1;
  static constexpr uintptr_t kFlagMask = kDummyFlag | kAliasFlag;
  static constexpr uintptr_t kExecutorMask = ~kFlagMask;
};
} // namespace detail

template <typename ExecutorT = Executor>
class ExecutorKeepAlive : private detail::ExecutorKeepAliveBase {
 public:
  ExecutorKeepAlive() = default;

  ~ExecutorKeepAlive() { reset(); }

  ExecutorKeepAlive(ExecutorKeepAlive&& other) noexcept
      : storage_(other.storage_) {
    other.storage_ = 0;
  }

  ExecutorKeepAlive(const ExecutorKeepAlive& other) noexcept;

  template <typename OtherExecutor>
  /* implicit */ ExecutorKeepAlive(
      ExecutorKeepAlive<OtherExecutor>&& other) noexcept
      : ExecutorKeepAlive(other.get(), other.storage_ & kFlagMask) {
    other.storage_ = 0;
  }

  /* implicit */ ExecutorKeepAlive(ExecutorT* executor);

  ExecutorKeepAlive& operator=(ExecutorKeepAlive&& other) noexcept {
    reset();
    storage_ = other.storage_;
    other.storage_ = 0;
    return *this;
  }

  void reset() noexcept;

  explicit operator bool() const { return storage_; }

  ExecutorT* get() const {
    return reinterpret_cast<ExecutorT*>(storage_ & kExecutorMask);
  }

  ExecutorT* operator->() const { return get(); }

  ExecutorKeepAlive copy() const;

  ExecutorKeepAlive get_alias() const {
    return ExecutorKeepAlive(storage_ | kAliasFlag);
  }

 private:
  friend class Executor;
  template <typename OtherExecutor>
  friend class ExecutorKeepAlive;

  ExecutorKeepAlive(ExecutorT* executor, uintptr_t flags) noexcept
      : storage_(reinterpret_cast<uintptr_t>(executor) | flags) {
    assert(executor);
    assert(!(reinterpret_cast<uintptr_t>(executor) & ~kExecutorMask));
    assert(!(flags & kExecutorMask));
  }

  explicit ExecutorKeepAlive(uintptr_t storage) noexcept : storage_(storage) {}

  uintptr_t storage_{0};
};

class Executor {
 public:
  virtual ~Executor() = default;
  virtual void run() = 0;

  template <typename ExecutorT = Executor>
  using KeepAlive = ExecutorKeepAlive<ExecutorT>;

  template <typename ExecutorT>
  static KeepAlive<ExecutorT> getKeepAliveToken(ExecutorT* executor) {
    if (!executor) {
      return {};
    }
    Executor* executorPtr = executor;
    if (executorPtr->keepAliveAcquire()) {
      return KeepAlive<ExecutorT>{executor, uintptr_t(0)};
    }
    return makeKeepAliveDummy(executor);
  }

 protected:
  template <typename>
  friend class ExecutorKeepAlive;

  template <typename ExecutorT>
  static bool isKeepAliveDummy(const KeepAlive<ExecutorT>& keepAlive) {
    return keepAlive.storage_ & KeepAlive<ExecutorT>::kDummyFlag;
  }

  template <typename ExecutorT>
  static KeepAlive<ExecutorT> makeKeepAliveDummy(ExecutorT* executor) {
    return KeepAlive<ExecutorT>{executor, KeepAlive<ExecutorT>::kDummyFlag};
  }

  virtual bool keepAliveAcquire() noexcept;
  virtual void keepAliveRelease() noexcept;
};

template <typename ExecutorT>
ExecutorKeepAlive<ExecutorT>::ExecutorKeepAlive(
    const ExecutorKeepAlive& other) noexcept
    : ExecutorKeepAlive(Executor::getKeepAliveToken(other.get())) {}

template <typename ExecutorT>
ExecutorKeepAlive<ExecutorT>::ExecutorKeepAlive(ExecutorT* executor) {
  *this = Executor::getKeepAliveToken(executor);
}

template <typename ExecutorT>
void ExecutorKeepAlive<ExecutorT>::reset() noexcept {
  if (Executor* executor = get()) {
    uintptr_t flags = storage_ & kFlagMask;
    storage_ = 0;
    if (!(flags & (kDummyFlag | kAliasFlag))) {
      executor->keepAliveRelease();
    }
  }
}

template <typename ExecutorT>
ExecutorKeepAlive<ExecutorT> ExecutorKeepAlive<ExecutorT>::copy() const {
  return Executor::isKeepAliveDummy(*this) ? Executor::makeKeepAliveDummy(get())
                                           : Executor::getKeepAliveToken(get());
}

} // namespace folly

using folly::Executor;
using KeepAlive = folly::Executor::KeepAlive<>;

class DerivedExecutor : public Executor {
 public:
  void run() override;
};
using DerivedKeepAlive = folly::Executor::KeepAlive<DerivedExecutor>;

KeepAlive& keep_alive_ref_from_elsewhere();
Executor* executor_for_keep_alive();
DerivedExecutor* derived_executor_for_keep_alive();

// Each token below is made here from an executor, so it is not an alias of an
// empty token: when it tests true, or its executor was checked, the executor
// is non-null, and so is its copy's.

void copy_of_tested_token_from_executor_ok() {
  Executor* executor = executor_for_keep_alive();
  if (executor == nullptr) {
    return;
  }
  KeepAlive ka(executor);
  if (ka) {
    KeepAlive copy = ka.copy();
    copy->run();
  }
}

void copy_of_token_from_executor_ok() {
  Executor* executor = executor_for_keep_alive();
  if (executor == nullptr) {
    return;
  }
  KeepAlive ka(executor);
  KeepAlive copy = ka.copy();
  copy->run();
}

void copy_constructor_of_token_from_executor_ok() {
  Executor* executor = executor_for_keep_alive();
  if (executor == nullptr) {
    return;
  }
  KeepAlive ka(executor);
  KeepAlive copy(ka);
  copy->run();
}

struct KeepAliveHolder {
  std::mutex mutex;
  bool closed{false};
  KeepAlive executor;
};

void copy_of_tested_token_in_holder_under_lock_ok(Executor* executor) {
  KeepAliveHolder holder;
  holder.executor = Executor::getKeepAliveToken(executor);
  KeepAlive copy;
  {
    std::lock_guard<std::mutex> lock(holder.mutex);
    if (holder.closed || !holder.executor) {
      return;
    }
    copy = holder.executor.copy();
  }
  copy->run();
}

void arrow_on_tested_token_from_executor_ok(Executor* executor) {
  KeepAlive ka = Executor::getKeepAliveToken(executor);
  if (ka) {
    ka->run();
  }
}

void copy_of_converted_token_from_executor_ok() {
  DerivedExecutor* executor = derived_executor_for_keep_alive();
  if (executor == nullptr) {
    return;
  }
  DerivedKeepAlive derived(executor);
  KeepAlive ka(std::move(derived));
  KeepAlive copy = ka.copy();
  copy->run();
}

void arrow_on_alias_of_token_from_executor_ok() {
  Executor* executor = executor_for_keep_alive();
  if (executor == nullptr) {
    return;
  }
  KeepAlive ka(executor);
  KeepAlive alias = ka.get_alias();
  alias->run();
}

// an empty token has a null executor, also after a converting move

void arrow_on_empty_token_bad() {
  KeepAlive ka;
  ka->run();
}

void copy_of_empty_token_bad() {
  KeepAlive ka;
  KeepAlive copy = ka.copy();
  copy->run();
}

void copy_of_token_tested_empty_bad(const KeepAlive& ka) {
  if (!ka) {
    KeepAlive copy = ka.copy();
    copy->run();
  }
}

void converting_move_of_empty_token_bad() {
  DerivedKeepAlive derived;
  KeepAlive ka(std::move(derived));
  ka->run();
}

void null_dereference_after_converting_move_of_empty_token_bad() {
  DerivedKeepAlive derived;
  KeepAlive ka(std::move(derived));
  int* pointer = nullptr;
  *pointer = 1;
}

// an alias of an empty token is true, but has a null executor

void arrow_on_tested_alias_of_empty_token_bad() {
  KeepAlive empty;
  KeepAlive alias = empty.get_alias();
  if (alias) {
    alias->run();
  }
}

void copy_of_tested_alias_of_empty_token_bad() {
  KeepAlive empty;
  KeepAlive alias = empty.get_alias();
  if (alias) {
    KeepAlive copy = alias.copy();
    copy->run();
  }
}

void alias_of_empty_token_tests_true_ok() {
  KeepAlive empty;
  KeepAlive alias = empty.get_alias();
  if (alias) {
    return;
  }
  int* pointer = nullptr;
  *pointer = 1;
}

void copy_of_tested_alias_of_empty_token_in_holder_bad() {
  KeepAliveHolder holder;
  KeepAlive empty;
  holder.executor = empty.get_alias();
  KeepAlive copy;
  {
    std::lock_guard<std::mutex> lock(holder.mutex);
    if (holder.closed || !holder.executor) {
      return;
    }
    copy = holder.executor.copy();
  }
  copy->run();
}

// A token whose origin the procedure does not see may be empty, or an alias of
// an empty token, which tests true: its copy may be empty.

void copy_of_untested_token_bad() {
  KeepAlive& ka = keep_alive_ref_from_elsewhere();
  KeepAlive copy = ka.copy();
  copy->run();
}

void copy_of_tested_unknown_token_bad() {
  KeepAlive& ka = keep_alive_ref_from_elsewhere();
  if (ka) {
    KeepAlive copy = ka.copy();
    copy->run();
  }
}

// The holder comes from elsewhere, so its token may be get_alias() of an empty
// token: true, with a null executor, so the copy may be empty. Holders in
// practice keep tokens made from executors, so this is reported as a known
// false positive.
// Revisit: only if such tokens may be assumed not to be aliases of empty ones.
void FP_copy_of_tested_token_in_unknown_holder_ok(
    const std::shared_ptr<KeepAliveHolder>& holder) {
  KeepAlive copy;
  {
    std::lock_guard<std::mutex> lock(holder->mutex);
    if (holder->closed || !holder->executor) {
      return;
    }
    copy = holder->executor.copy();
  }
  copy->run();
}

// A helper hands out the executor of a temporary token as a reference, and its
// result starts out null, as in a helper that traps the getter's exception. The
// token's destructor tests get() after the read, and that branch is reported:
// the null takes the attribute of the helper's own null constant, and the
// access trace holds a null constant only because the static initializer of
// the flag mask shifts by the literal 0. The getter, seen or not, never returns
// an empty token here.
// Revisit: when a null constant that only reached the value as an operand of
// arithmetic with a non-zero result no longer counts for showing the access.

KeepAlive keep_alive_by_value_from_elsewhere();

Executor& executor_of_temporary_token_null_initialized() {
  Executor* executor = nullptr;
  executor = keep_alive_by_value_from_elsewhere().get();
  return *executor;
}

void FP_run_executor_of_temporary_token_null_initialized_ok() {
  executor_of_temporary_token_null_initialized().run();
}

// without the null constant, the same read is not reported
Executor& executor_of_temporary_token() {
  return *keep_alive_by_value_from_elsewhere().get();
}

void run_executor_of_temporary_token_ok() { executor_of_temporary_token().run(); }

// nor when the token is kept while its executor is used
void run_executor_of_kept_token_null_initialized_ok() {
  Executor* executor = nullptr;
  KeepAlive ka = keep_alive_by_value_from_elsewhere();
  executor = ka.get();
  executor->run();
}

[[noreturn]] void fail_without_executor();

// a temporary token made from a checked executor: its get() is that executor
Executor& executor_of_temporary_token_from_checked_executor() {
  Executor* executor = nullptr;
  Executor* checked = executor_for_keep_alive();
  if (checked == nullptr) {
    fail_without_executor();
  }
  executor = Executor::getKeepAliveToken(checked).get();
  return *executor;
}

void run_executor_of_temporary_token_from_checked_executor_ok() {
  executor_of_temporary_token_from_checked_executor().run();
}

// still reported: a null executor reference, and a weak token that is empty
// when no executor is ready

Executor& null_executor_ref() {
  Executor* executor = nullptr;
  return *executor;
}

void run_null_executor_ref_bad() { null_executor_ref().run(); }

bool executor_ready();

KeepAlive weak_keep_alive() {
  if (executor_ready()) {
    return keep_alive_by_value_from_elsewhere();
  }
  return {};
}

void run_executor_of_weak_token_bad() {
  Executor* executor = weak_keep_alive().get();
  executor->run();
}
