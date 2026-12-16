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

// pop_back() and a resize() that shrinks destroy the elements they remove when
// they remove them, also at a size that is not a constant, and only once.

struct Owner {
  int* ptr;
  ~Owner() { delete ptr; }
};

void pop_twice_then_clear_use_after_delete_bad(std::vector<Owner>& v, int* p) {
  if (v.size() < 3 || v.size() > 4) {
    return;
  }
  v[2].ptr = p;
  v.pop_back();
  v.pop_back();
  v.clear();
  *p = 1;
}

struct MallocOwner {
  int* ptr;
  ~MallocOwner() { free(ptr); }
};

void resize_shrink_then_scope_end_no_leak_ok(size_t n, size_t m) {
  std::vector<MallocOwner> v(n);
  if (v.size() < 3 || m > 2) {
    return;
  }
  v[2].ptr = (int*)malloc(sizeof(int));
  v.resize(m);
}

void known_size_resize_then_clear_use_after_delete_bad(std::vector<Owner>& v,
                                                       int* p) {
  if (v.size() != 3) {
    return;
  }
  v[2].ptr = p;
  v.resize(1);
  v.clear();
  *p = 1;
}

// at a constant size, pop_back() destroys the element in the slot itself
void known_size_pop_then_clear_ok(std::vector<Owner>& v) {
  if (v.size() != 3) {
    return;
  }
  v[2].ptr = new int(1);
  v.pop_back();
  v.clear();
}

void resize_then_use_before_clear_bad(std::vector<Owner>& v, int* p) {
  if (v.size() != 3) {
    return;
  }
  v[2].ptr = p;
  v.resize(1);
  *p = 1;
}

struct Stop {
  bool* flag = nullptr;
  ~Stop() {
    if (flag && *flag) {
      std::abort();
    }
  }
};

// the path that dereferences null has size 2 before pop_back(), which then
// destroys v[1], whose destructor returns
void symbolic_pop_then_null_deref_bad(std::vector<Stop>& v) {
  if (v.size() < 2 || v.size() > 3) {
    return;
  }
  v[0].flag = nullptr;
  bool stop = false;
  v[1].flag = &stop;
  v.pop_back();
  if (v.size() == 1) {
    stop = true;
    int* p = nullptr;
    *p = 1;
  } else {
    v[1].flag = nullptr;
  }
}

void symbolic_resize_then_clear_null_deref_bad(std::vector<Stop>& v) {
  if (v.size() < 2 || v.size() > 3) {
    return;
  }
  v[0].flag = nullptr;
  bool stop = false;
  v[1].flag = &stop;
  v.resize(v.size() - 1);
  if (v.size() == 1) {
    stop = true;
    v.clear();
    int* p = nullptr;
    *p = 1;
  } else {
    v[1].flag = nullptr;
  }
}

struct Observer {
  int* p = nullptr;
  ~Observer() {
    if (p) {
      *p = 7;
    }
  }
};

// resize() destroys v[2] before the delete
void resize_destroys_before_delete_ok(std::vector<Observer>& v) {
  if (v.size() != 3) {
    return;
  }
  int* p = new int(1);
  v[2].p = p;
  v.resize(1);
  delete p;
  v.clear();
}

struct CheckingOwner {
  int* p = nullptr;
  ~CheckingOwner() {
    if (p && *p == 7) {
      delete p;
    }
  }
};

// resize() destroys v[2] while *p is still 1
void resize_destroys_before_write_ok(std::vector<CheckingOwner>& v) {
  if (v.size() != 3) {
    return;
  }
  int* p = new int(1);
  v[2].p = p;
  v.resize(1);
  *p = 7;
  v.clear();
  *p = 9;
  delete p;
}

// A helper that shrinks a vector of a size it tested ends the lifetime of the
// elements it removes when it removes them, also of those that only its callers
// wrote to, so clear() does not destroy them again later.

void shrink_observers_to_one(std::vector<Observer>& v) {
  if (v.size() == 3) {
    v.resize(1);
  }
}

void helper_resize_then_delete_ok(std::vector<Observer>& v) {
  if (v.size() != 3) {
    return;
  }
  int* p = new int(1);
  v[2].p = p;
  shrink_observers_to_one(v);
  delete p;
  v.clear();
}

void shrink_owners_to_one(std::vector<Owner>& v) {
  if (v.size() == 3) {
    v.resize(1);
  }
}

void helper_resize_then_stale_access_bad(std::vector<Owner>& v) {
  if (v.size() != 3) {
    return;
  }
  Owner& last = v[2];
  last.ptr = nullptr;
  shrink_owners_to_one(v);
  last.ptr = nullptr;
}

// FN: the helper does not reach into v[2], so it does not run its destructor,
// which would make what follows depend on the fields of the elements
void FN_helper_resize_then_use_after_delete_bad(std::vector<Owner>& v, int* p) {
  if (v.size() != 3) {
    return;
  }
  v[2].ptr = p;
  shrink_owners_to_one(v);
  *p = 1;
}

// the size says that v[2] is an element, so resize() ends its lifetime
void known_size_resize_address_only_stale_access_bad(std::vector<Slot>& v) {
  if (v.size() != 3) {
    return;
  }
  Slot* last = &v[2];
  v.resize(1);
  last->x = 2;
}

// FN: v[2] may be past the end and the program did not write to it, so
// resize() cannot tell that it is an element and does not end its lifetime
void FN_resize_address_only_stale_access_bad(std::vector<Slot>& v, size_t n) {
  if (v.size() < 2 || n > 1) {
    return;
  }
  Slot* last = &v[2];
  v.resize(n);
  last->x = 2;
}

// Telling apart the sizes that resize() can leave, or the elements that
// pop_back() can remove, makes a bounded number of cases that still covers
// every size: here the one that leaves the vector as it was, and the one where
// the popped element is none of those written to.

void resize_twenty_slots_latent(std::vector<Slot>& v, size_t n) {
  if (v.size() != 20 || n > 20) {
    return;
  }
  v[0].x = 0;
  v[1].x = 1;
  v[2].x = 2;
  v[3].x = 3;
  v[4].x = 4;
  v[5].x = 5;
  v[6].x = 6;
  v[7].x = 7;
  v[8].x = 8;
  v[9].x = 9;
  v[10].x = 10;
  v[11].x = 11;
  v[12].x = 12;
  v[13].x = 13;
  v[14].x = 14;
  v[15].x = 15;
  v[16].x = 16;
  v[17].x = 17;
  v[18].x = 18;
  v[19].x = 19;
  v.resize(n);
  if (n == 20) {
    int* p = nullptr;
    *p = 1;
  }
}

void resize_twenty_slots_unchanged_null_deref_bad() {
  std::vector<Slot> v;
  v.resize(20);
  resize_twenty_slots_latent(v, 20);
}

void pop_after_twenty_slots_null_deref_bad(std::vector<Slot>& v) {
  v[0].x = 0;
  v[1].x = 1;
  v[2].x = 2;
  v[3].x = 3;
  v[4].x = 4;
  v[5].x = 5;
  v[6].x = 6;
  v[7].x = 7;
  v[8].x = 8;
  v[9].x = 9;
  v[10].x = 10;
  v[11].x = 11;
  v[12].x = 12;
  v[13].x = 13;
  v[14].x = 14;
  v[15].x = 15;
  v[16].x = 16;
  v[17].x = 17;
  v[18].x = 18;
  v[19].x = 19;
  v.pop_back();
  if (v.size() == 20) {
    int* p = nullptr;
    *p = 1;
  }
}

} // namespace vector_element_address_nonnull
