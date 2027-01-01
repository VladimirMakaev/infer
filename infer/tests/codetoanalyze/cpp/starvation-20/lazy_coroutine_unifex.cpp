/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <coroutine>
#include <mutex>
#include <utility>

// The shape of libunifex's lazy task. [unifex::task<T>] is an alias of a type nested in a class
// template, so the frontend only ever sees the nested type, [unifex::_task::_task<T, false>::type];
// [unifex::sync_wait] is an object, so calling it calls its [operator()].
namespace unifex {
namespace _task {
template <typename T, bool nothrow>
struct _task {
  struct type {
    using promise_type = type;
    bool await_ready() noexcept;
    std::coroutine_handle<> await_suspend(std::coroutine_handle<>) noexcept;
    void await_resume() noexcept;
    type get_return_object();
    std::suspend_always initial_suspend() noexcept { return {}; }
    std::suspend_always final_suspend() noexcept { return {}; }
    void return_void();
    void unhandled_exception() {}
  };
};
} // namespace _task
template <typename T>
using task = typename _task::_task<T, false>::type;
template <typename T>
using nothrow_task = typename _task::_task<T, true>::type;

// runs the task to completion on the calling thread
namespace _sync_wait_cpo {
struct _fn {
  template <typename Sender>
  void operator()(Sender&& sender) const;
};
} // namespace _sync_wait_cpo
inline constexpr _sync_wait_cpo::_fn sync_wait{};

// runs the task later, on the scheduler
struct scheduler {};
template <typename Sender>
void detached_spawn_on(scheduler s, Sender&& sender);
} // namespace unifex

namespace folly {
namespace coro {
template <typename T>
struct Task {
  using promise_type = Task<T>;
  Task<T> get_return_object();
  std::suspend_always initial_suspend() noexcept { return {}; }
  std::suspend_always final_suspend() noexcept { return {}; }
  void return_void();
  void unhandled_exception() {}
};
template <typename T>
void blockingWait(Task<T>);
} // namespace coro
} // namespace folly

// an eager task type: its body runs at creation
template <typename T>
struct EagerTask {
  using promise_type = EagerTask<T>;
  EagerTask<T> get_return_object();
  std::suspend_never initial_suspend() noexcept { return {}; }
  std::suspend_always final_suspend() noexcept { return {}; }
  void return_void();
  void unhandled_exception() {}
};

// As in lazy_coroutine_creation.cpp, every shape has its own mutex, inverted against the shared
// publish_ by its own partner, so each shape is its own canonical lock pair and per-file
// deduplication cannot let one shape hide another.
namespace lazy_coroutine_unifex {

class C {
 public:
  void takes_publish() { std::lock_guard<std::mutex> g(publish_); }

  unifex::task<void> body() {
    takes_publish();
    co_return;
  }

  unifex::nothrow_task<void> nothrow_body() {
    takes_publish();
    co_return;
  }

  // <int>, not <void>: lazy_coroutine_creation.cpp instantiates the <void> ones, and the suite
  // refuses a procedure name defined in two files
  folly::coro::Task<int> folly_body() {
    takes_publish();
    co_return;
  }

  EagerTask<int> eager_body() {
    takes_publish();
    co_return;
  }

  // ---- handing the lazy task to a scheduler under a lock does not run its body here ----------
  void partner_spawn() {
    std::lock_guard<std::mutex> g1(publish_);
    std::lock_guard<std::mutex> g2(spawn_);
  }

  void spawn_under_lock_ok(unifex::scheduler s) {
    std::lock_guard<std::mutex> g(spawn_);
    unifex::detached_spawn_on(s, body());
  }

  // ---- nor does only creating it -------------------------------------------------------------
  void partner_create() {
    std::lock_guard<std::mutex> g1(publish_);
    std::lock_guard<std::mutex> g2(create_);
  }

  void create_under_lock_ok() {
    std::lock_guard<std::mutex> g(create_);
    unifex::task<void> t = body();
  }

  void partner_create_nothrow() {
    std::lock_guard<std::mutex> g1(publish_);
    std::lock_guard<std::mutex> g2(create_nothrow_);
  }

  void create_nothrow_under_lock_ok() {
    std::lock_guard<std::mutex> g(create_nothrow_);
    unifex::nothrow_task<void> t = nothrow_body();
  }

  // ---- sync_wait runs the body on this thread ------------------------------------------------
  void partner_sync_wait_bad() {
    std::lock_guard<std::mutex> g1(publish_);
    std::lock_guard<std::mutex> g2(sync_wait_);
  }

  void sync_wait_under_lock_bad() {
    std::lock_guard<std::mutex> g(sync_wait_);
    unifex::sync_wait(body());
  }

  void partner_sync_wait_local_bad() {
    std::lock_guard<std::mutex> g1(publish_);
    std::lock_guard<std::mutex> g2(sync_wait_local_);
  }

  void sync_wait_local_under_lock_bad() {
    auto t = body();
    std::lock_guard<std::mutex> g(sync_wait_local_);
    unifex::sync_wait(std::move(t));
  }

  // ---- co_await runs the body here -----------------------------------------------------------
  void partner_await_bad() {
    std::lock_guard<std::mutex> g1(publish_);
    std::lock_guard<std::mutex> g2(await_);
  }

  unifex::task<void> await_under_lock_bad() {
    {
      std::lock_guard<std::mutex> g(await_);
      co_await body();
    }
    co_return;
  }

  // ---- folly::coro::blockingWait runs the body on this thread --------------------------------
  void partner_blocking_wait_bad() {
    std::lock_guard<std::mutex> g1(publish_);
    std::lock_guard<std::mutex> g2(blocking_wait_);
  }

  void blocking_wait_under_lock_bad() {
    std::lock_guard<std::mutex> g(blocking_wait_);
    folly::coro::blockingWait(folly_body());
  }

  // ---- an eager coroutine runs its body at creation ------------------------------------------
  void partner_eager_bad() {
    std::lock_guard<std::mutex> g1(publish_);
    std::lock_guard<std::mutex> g2(eager_);
  }

  void create_eager_under_lock_bad() {
    std::lock_guard<std::mutex> g(eager_);
    EagerTask<int> t = eager_body();
  }

  // ---- a plain call under the lock -----------------------------------------------------------
  void partner_sync_bad() {
    std::lock_guard<std::mutex> g1(publish_);
    std::lock_guard<std::mutex> g2(sync_);
  }

  void sync_under_lock_bad() {
    std::lock_guard<std::mutex> g(sync_);
    takes_publish();
  }

 private:
  std::mutex publish_;
  std::mutex spawn_;
  std::mutex create_;
  std::mutex create_nothrow_;
  std::mutex sync_wait_;
  std::mutex sync_wait_local_;
  std::mutex await_;
  std::mutex blocking_wait_;
  std::mutex eager_;
  std::mutex sync_;
};

} // namespace lazy_coroutine_unifex
