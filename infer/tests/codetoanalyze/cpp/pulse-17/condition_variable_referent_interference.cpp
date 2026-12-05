/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// While the lock is released, the model of `cv.wait(lock, pred)` gives what
// the predicate's `this` points to an unknown effect. A null that another
// thread causes through an object that a reference member of `this` refers to
// then depends on the caller: it is reported only in a caller that sets that
// object up, and is missed otherwise. Each case below comes with the
// mutex-protected code that another thread runs to cause it, so the FN_ cases
// are real null dereferences. The other cases are controls that must stay
// reported.

#include <chrono>
#include <condition_variable>
#include <mutex>
#include <queue>

namespace condition_variable_referent_interference {

int* checked(int* p) {
  static int value = 42;
  return p == nullptr ? nullptr : &value;
}

struct Direct {
  int* ptr;
  int* read() const { return checked(ptr); }
  void set(int* p) { ptr = p; }
};

struct Nested {
  Direct leaf;
  int* read() const { return leaf.read(); }
  void set(int* p) { leaf.set(p); }
};

struct Indirect {
  int*& ptr;
  int* read() const { return checked(ptr); }
  void set(int* p) { ptr = p; }
};

template <class Payload>
struct Waiter {
  Payload& source;
  std::mutex mutex;
  std::condition_variable cv;
  bool ready = false;

  void await_ready() {
    std::unique_lock<std::mutex> lock(mutex);
    cv.wait(lock, [this] { return ready; });
  }

  // run by another thread while a caller of [await_ready] waits
  void clear_and_wake() {
    std::lock_guard<std::mutex> lock(mutex);
    source.set(nullptr);
    ready = true;
    cv.notify_one();
  }
};

// Known false negative: [alias] is the object that [w.source] refers to when
// the callers below pass it, but not in every calling context, so the null is
// reported in those callers and not here.
template <class Payload>
int FN_read_after_callee_wait_bad(Waiter<Payload>& w, Payload& alias) {
  static int value = 42;
  alias.set(&value);
  w.ready = false;
  w.await_ready();
  return *w.source.read();
}

int direct_read_after_callee_wait_bad(Waiter<Direct>& w) {
  return FN_read_after_callee_wait_bad(w, w.source);
}

int nested_read_after_callee_wait_bad(Waiter<Nested>& w) {
  return FN_read_after_callee_wait_bad(w, w.source);
}

int indirect_read_after_callee_wait_bad(Waiter<Indirect>& w) {
  return FN_read_after_callee_wait_bad(w, w.source);
}

// the waiting procedure sets the object up itself
int set_then_callee_wait_bad(Waiter<Nested>& w) {
  static int value = 42;
  w.source.set(&value);
  w.ready = false;
  w.await_ready();
  return *w.source.read();
}

struct ConstViewWaiter {
  const Nested& source;
  std::mutex mutex;
  std::condition_variable cv;
  bool ready = false;

  void await_ready() {
    std::unique_lock<std::mutex> lock(mutex);
    cv.wait(lock, [this] { return ready; });
  }
};

// run by another thread while [FN_const_view_after_callee_wait_bad] waits
void clear_underlying_and_wake(Nested& underlying, ConstViewWaiter& w) {
  std::lock_guard<std::mutex> lock(w.mutex);
  underlying.set(nullptr);
  w.ready = true;
  w.cv.notify_one();
}

// Known false negative: [underlying] is the object that [w.source] refers to,
// and [clear_underlying_and_wake] clears it through [underlying] while the
// lock is released: a const view does not stop it.
int FN_const_view_after_callee_wait_bad(Nested& underlying,
                                        ConstViewWaiter& w) {
  static int value = 42;
  underlying.set(&value);
  w.ready = false;
  w.await_ready();
  return *w.source.read();
}

struct Slot {
  int* current;
  int* get() const {
    static int value = 7;
    if (current == nullptr) {
      return nullptr;
    }
    return &value;
  }
};

struct TimedWaiter {
  Slot& slot;
  std::mutex mutex;
  std::condition_variable cv;
  bool ready = false;

  // Known false negative: another thread can clear the slot and then wake
  // this one before the timeout.
  int FN_read_after_wait_for_bad() {
    std::unique_lock<std::mutex> lock(mutex);
    if (!cv.wait_for(lock, std::chrono::seconds(1), [this] { return ready; })) {
      return -1;
    }
    return *slot.get();
  }

  void clear_and_wake() {
    std::lock_guard<std::mutex> lock(mutex);
    slot.current = nullptr;
    ready = true;
    cv.notify_one();
  }
};

struct Queue {
  std::queue<int*> items;
  int* take() {
    if (items.empty()) {
      return nullptr;
    }
    int* item = items.front();
    items.pop();
    return item;
  }
};

struct QueueWaiter {
  Queue& source;
  std::mutex mutex;
  std::condition_variable cv;
  bool ready = false;

  // Known false negative: another thread can drain the queue and then wake
  // this one.
  int FN_take_after_wait_bad() {
    std::unique_lock<std::mutex> lock(mutex);
    cv.wait(lock, [this] { return ready; });
    return *source.take();
  }

  void drain_and_wake() {
    std::lock_guard<std::mutex> lock(mutex);
    while (!source.items.empty()) {
      source.items.pop();
    }
    ready = true;
    cv.notify_one();
  }
};

} // namespace condition_variable_referent_interference
