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
