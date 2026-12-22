/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
#include <mutex>
#include <thread>
#include <utility>
#include <vector>

namespace std_thread {

int default_constructed_not_joinable_ok() {
  std::thread t;
  if (t.joinable()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int started_joinable_bad() {
  std::thread t([] {});
  if (t.joinable()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int moved_from_not_joinable_ok() {
  std::thread t1([] {});
  std::thread t2(std::move(t1));
  t2.join();
  if (t1.joinable()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int move_assigned_from_not_joinable_ok() {
  std::thread t1([] {});
  std::thread t2;
  t2 = std::move(t1);
  t2.join();
  if (t1.joinable()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int moved_to_joinable_bad() {
  std::thread t1([] {});
  std::thread t2(std::move(t1));
  if (t2.joinable()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// moved into the vector, t is no longer joinable
int moved_into_vector_bad(std::vector<std::thread>& threads) {
  std::thread t([] {});
  threads.push_back(std::move(t));
  if (!t.joinable()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int joined_not_joinable_ok() {
  std::thread t([] {});
  t.join();
  if (t.joinable()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int detached_not_joinable_ok() {
  std::thread t([] {});
  t.detach();
  if (t.joinable()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int swapped_joinable_bad() {
  std::thread t1([] {});
  std::thread t2;
  t1.swap(t2);
  if (t2.joinable()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int move_assignment_returns_destination_ok() {
  std::thread src;
  std::thread dst;
  std::thread& result = (dst = std::move(src));
  if (&result != &dst) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int move_assignment_result_not_joinable_ok() {
  std::thread src;
  std::thread dst;
  if ((dst = std::move(src)).joinable()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// none of the threads may be joinable: one path, whatever the number of threads
int none_of_six_joinable_bad(std::thread& a,
                             std::thread& b,
                             std::thread& c,
                             std::thread& d,
                             std::thread& e,
                             std::thread& f) {
  int n = a.joinable() + b.joinable() + c.joinable() + d.joinable() +
          e.joinable() + f.joinable();
  if (n == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// FP: Pulse misses the write a thread's callable makes through a captured reference
int FP_callable_writes_captured_ref() {
  int x = 0;
  int* p = nullptr;
  std::thread t([&p, &x] { p = &x; });
  t.join();
  return *p;
}

int native_handle_keeps_joinable_ok() {
  std::thread t([] {});
  const bool before = t.joinable();
  (void)t.native_handle();
  const bool after = t.joinable();
  t.join();
  if (before != after) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int get_id_keeps_joinable_ok() {
  std::thread t([] {});
  const bool before = t.joinable();
  (void)t.get_id();
  const bool after = t.joinable();
  t.join();
  if (before != after) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// a thread reachable from a global may be started by code Pulse does not see
std::thread* escaped_thread;

void start_escaped_thread() { *escaped_thread = std::thread([] {}); }

struct StartsOnCopy {
  StartsOnCopy() = default;
  StartsOnCopy(const StartsOnCopy&) { start_escaped_thread(); }
  void operator()() const {}
};

// the new thread copies its callable before its constructor returns
int escaped_thread_started_by_callable_copy_bad() {
  std::thread t;
  escaped_thread = &t;
  StartsOnCopy task;
  std::thread runner(task);
  runner.join();
  if (t.joinable()) {
    t.join();
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// join() waits for the thread that started it
int escaped_thread_started_by_joined_worker_bad() {
  std::thread t;
  escaped_thread = &t;
  std::thread runner(start_escaped_thread);
  runner.join();
  if (t.joinable()) {
    t.join();
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int escaped_thread_reads_twice_ok() {
  std::thread t;
  escaped_thread = &t;
  const bool before = t.joinable();
  (void)t.native_handle();
  const bool after = t.joinable();
  if (before != after) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int thread_not_escaped_ok() {
  std::thread escaped;
  std::thread kept;
  escaped_thread = &escaped;
  std::thread runner(start_escaped_thread);
  runner.join();
  if (kept.joinable()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// the callable of the worker refers to the thread
int captured_thread_started_by_joined_worker_bad() {
  std::thread t;
  std::thread runner([&t] { t = std::thread([] {}); });
  runner.join();
  if (t.joinable()) {
    t.join();
    int* p = nullptr;
    return *p;
  }
  return 0;
}

void wait_for_main();
void notify_worker();

// the worker may start the thread again after it is joined here
int captured_thread_restarted_after_join_bad() {
  std::thread t([] {});
  std::thread runner([&t] {
    wait_for_main();
    t = std::thread([] {});
  });
  t.join();
  notify_worker();
  runner.join();
  if (t.joinable()) {
    t.join();
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct MutableSlot {
  mutable std::thread task;
};

struct Slot {
  std::thread task;
};

void start_mutable(const MutableSlot& slot);
void start_const_ref(const std::thread& t);
void retain_slot(Slot* slot);
void retain_thread(std::thread* t);
void start_retained();

// a const reference still lets the callee start a mutable member
int mutable_member_bad() {
  MutableSlot slot;
  start_mutable(slot);
  if (slot.task.joinable()) {
    slot.task.join();
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// ... or the object itself, with a const_cast
int const_ref_to_nonconst_bad() {
  std::thread t;
  start_const_ref(t);
  if (t.joinable()) {
    t.join();
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// the holder is kept: the member it starts later is the one written here
int retained_subobject_bad() {
  Slot slot;
  retain_slot(&slot);
  slot.task = std::thread([] {});
  slot.task.join();
  start_retained();
  if (slot.task.joinable()) {
    slot.task.join();
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int kept_then_joined_bad() {
  std::thread t([] {});
  retain_thread(&t);
  t.join();
  start_retained();
  if (t.joinable()) {
    t.join();
    int* p = nullptr;
    return *p;
  }
  return 0;
}

void finish(std::thread& t) { t.join(); }

int known_join_then_restart_bad() {
  std::thread t([] {});
  retain_thread(&t);
  finish(t);
  start_retained();
  if (t.joinable()) {
    t.join();
    int* p = nullptr;
    return *p;
  }
  return 0;
}

bool is_running(const std::thread& t) { return t.joinable(); }

// a call whose body only reads the thread keeps what is known of it
int known_read_only_call_ok() {
  std::thread t([] {});
  const bool before = t.joinable();
  is_running(t);
  const bool after = t.joinable();
  t.join();
  if (before != after) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct ThreadSlot {
  std::thread* pointer;
};

void retain_thread_slot(ThreadSlot* slot);
void start_from_slot();
void retain_const_thread(const std::thread& t);
void start_retained_const_thread();
void describe(const std::thread& t);
void tick();
std::thread* thread_slot();
std::thread& thread_ref();
void get_thread_slot(std::thread** out);

// the slot is given away before the thread exists: the thread linked to it later escapes too
int published_after_escape_bad() {
  ThreadSlot slot{nullptr};
  retain_thread_slot(&slot);
  std::thread thread;
  slot.pointer = &thread;
  start_from_slot();
  if (thread.joinable()) {
    thread.join();
    int* p = nullptr;
    return *p;
  }
  return 0;
}

void publish(std::thread& t) { retain_const_thread(t); }

// a known helper gives the thread to unknown code: its summary carries the escape
int escape_through_wrapper_bad() {
  std::thread thread;
  publish(thread);
  start_retained_const_thread();
  if (thread.joinable()) {
    thread.join();
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int direct_escape_bad() {
  std::thread thread;
  retain_const_thread(thread);
  start_retained_const_thread();
  if (thread.joinable()) {
    thread.join();
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// unknown code that is given a thread may only read it: two reads around it agree
int describe_keeps_joinable_ok() {
  std::thread t([] {});
  const bool before = t.joinable();
  describe(t);
  const bool after = t.joinable();
  t.join();
  if (before != after) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int immutable_recheck_ok() {
  const std::thread thread;
  const bool before = thread.joinable();
  describe(thread);
  if (before != thread.joinable()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// a thread whose address unknown code returns: that code may join it later
int returned_slot_joined_by_opaque_bad() {
  std::thread* slot = thread_slot();
  *slot = std::thread([] {});
  tick();
  if (!slot->joinable()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int returned_ref_restarted_by_opaque_bad() {
  std::thread& t = thread_ref();
  if (t.joinable()) {
    t.join();
  }
  tick();
  if (t.joinable()) {
    t.join();
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int out_param_slot_restarted_bad() {
  std::thread* s = nullptr;
  get_thread_slot(&s);
  *s = std::thread([] {});
  s->join();
  tick();
  if (s->joinable()) {
    s->join();
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct Owner {
  int get() const { return value; }
  int value = 0;
};

// the owner is set whenever the thread is joinable: both are moved out together under the lock
class Worker {
 public:
  ~Worker() { stop(); }

  void start() {
    std::lock_guard<std::mutex> lock(mutex_);
    owner_ = std::make_shared<Owner>();
    thread_ = std::thread([] {});
  }

  void start_without_owner() {
    std::lock_guard<std::mutex> lock(mutex_);
    thread_ = std::thread([] {});
  }

  int stop() {
    std::thread thread;
    std::shared_ptr<const Owner> owner;
    {
      std::lock_guard<std::mutex> lock(mutex_);
      thread = std::move(thread_);
      owner = std::move(owner_);
    }
    int n = 0;
    if (thread.joinable()) {
      n = owner->get();
      thread.join();
    }
    return n;
  }

  int stop_construct() {
    std::unique_lock<std::mutex> lock(mutex_);
    std::thread thread(std::move(thread_));
    std::shared_ptr<const Owner> owner(std::move(owner_));
    lock.unlock();
    int n = 0;
    if (thread.joinable()) {
      n = owner->get();
      thread.join();
    }
    return n;
  }

 private:
  std::mutex mutex_;
  std::shared_ptr<const Owner> owner_;
  std::thread thread_;
};

void worker_start_stop_ok() {
  Worker w;
  w.start();
  w.stop();
}

void worker_start_stop_construct_ok() {
  Worker w;
  w.start();
  w.stop_construct();
}

void worker_never_started_ok() { Worker w; }

void worker_never_started_stop_construct_ok() {
  Worker w;
  w.stop_construct();
}

void worker_started_without_owner_bad() {
  Worker w;
  w.start_without_owner();
  w.stop();
}

} // namespace std_thread
