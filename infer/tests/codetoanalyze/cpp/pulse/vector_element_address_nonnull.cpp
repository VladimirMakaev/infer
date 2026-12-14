/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <functional>
#include <memory>
#include <utility>
#include <vector>

namespace vector_element_address_nonnull {

// Destroying a vector, or popping its last element, destroys elements that
// live in its storage, so their addresses are not null. A helper that tests an
// argument against null, then uses and destroys elements, must not report a
// caller's null for that argument as dereferenced.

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

  // requires a non-empty queue whose last callback is callable
  void run_last(int* stats) {
    if (stats != nullptr) {
      *stats += 1;
    }
    pending_.back()();
    pending_.pop_back();
  }
};

void flush_null_stats_ok(Queue& q) { q.flush(nullptr); }

// [q] meets the requirement of [run_last]
void run_last_null_stats_ok(Queue& q) { q.run_last(nullptr); }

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

// The null comes from a default-constructed shared_ptr inside the argument,
// as in a promise that stores its result and runs its callbacks.

template <typename T>
struct Promise;

template <typename T>
struct Future {
  Future() = default;
  std::shared_ptr<Promise<T>> promise_;
};

struct Result {
  Result() = default;
  explicit Result(int code) : code_(code) {}
  int code_ = 0;
  Future<Result> future_;
};

template <typename T>
struct Promise {
  void resolve(const T& result) {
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

// the entries of [waiting] are non-null
void resolve_all_ok(std::vector<std::shared_ptr<Promise<Result>>>& waiting) {
  for (auto& promise : waiting) {
    promise->resolve(Result(1));
  }
}

// A helper that formed [begin()] of a vector it does not know the size of,
// then destroyed the elements, must still return when the vector is empty: it
// destroys nothing then, so the caller goes on to its use after delete.

struct Stops {
  ~Stops() { std::abort(); }
};

void clear_after_begin(std::vector<Stops>& v) {
  (void)v.begin();
  v.clear();
}

void destroy_after_begin(std::vector<Stops>& v) {
  auto moved = std::move(v);
  (void)moved.begin();
}

void empty_clear_use_after_delete_bad() {
  std::vector<Stops> empty;
  int* p = new int(1);
  delete p;
  clear_after_begin(empty);
  *p = 1;
}

void moved_empty_use_after_delete_bad() {
  std::vector<Stops> empty;
  int* p = new int(1);
  delete p;
  destroy_after_begin(empty);
  *p = 1;
}

// libc++ destroys the elements of a vector from the back, in clear() as when
// it goes out of scope: v[1] before v[0], whichever was written first.

struct Action {
  int* ptr;
  bool release;
  ~Action() {
    if (release) {
      delete ptr;
    } else {
      *ptr = 42;
    }
  }
};

void clear_from_the_back_bad() {
  std::vector<Action> v(2);
  int* p = new int(1);
  v[1].ptr = p;
  v[1].release = true;
  v[0].ptr = p;
  v[0].release = false;
  v.clear();
}

void clear_from_the_back_ok() {
  std::vector<Action> v(2);
  int* p = new int(1);
  v[1].ptr = p;
  v[1].release = false;
  v[0].ptr = p;
  v[0].release = true;
  v.clear();
}

void destroy_from_the_back_bad() {
  std::vector<Action> v(2);
  int* p = new int(1);
  v[1].ptr = p;
  v[1].release = true;
  v[0].ptr = p;
  v[0].release = false;
}

void destroy_from_the_back_ok() {
  std::vector<Action> v(2);
  int* p = new int(1);
  v[1].ptr = p;
  v[1].release = false;
  v[0].ptr = p;
  v[0].release = true;
}

void clear_front_written_first_bad() {
  std::vector<Action> v(2);
  int* p = new int(1);
  v[0].ptr = p;
  v[0].release = false;
  v[1].ptr = p;
  v[1].release = true;
  v.clear();
}

void clear_front_written_first_ok() {
  std::vector<Action> v(2);
  int* p = new int(1);
  v[0].ptr = p;
  v[0].release = true;
  v[1].ptr = p;
  v[1].release = false;
  v.clear();
}

// A slot the program reached into is past the end once the size drops below
// it, after pop_back() or a resize() that shrinks: destroying the elements must
// still return then, so the null dereference that follows is reported.

struct Slot {
  int x;
  ~Slot() {}
};

void pop_twice_then_clear_bad(std::vector<Slot>& v) {
  if (v.size() < 3 || v.size() > 4) {
    return;
  }
  v[2].x = 1;
  v.pop_back();
  v.pop_back();
  v.clear();
  int* p = nullptr;
  *p = 1;
}

void resize_shrink_then_scope_end_bad(size_t n) {
  {
    std::vector<Slot> v(n);
    if (v.size() < 3 || v.size() > 4) {
      return;
    }
    v[2].x = 1;
    v.resize(v.size() - 2);
  }
  int* p = nullptr;
  *p = 1;
}

void drop_two(std::vector<Slot>& v) {
  v.pop_back();
  v.pop_back();
}

void callee_shrink_then_clear_bad(std::vector<Slot>& v) {
  if (v.size() < 3 || v.size() > 4) {
    return;
  }
  v[2].x = 1;
  drop_two(v);
  v.clear();
  int* p = nullptr;
  *p = 1;
}

} // namespace vector_element_address_nonnull
