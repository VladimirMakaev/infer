/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <atomic>
#include <thread>
#include <unistd.h>
#include <utility>

// A thread may change the atomics its callable writes at any point until it is
// joined, so their values are not known after std::thread starts or joins it.
namespace thread_atomic {

void store_then_join_bad() {
  std::atomic<int> state{0};
  state.store(1);
  std::thread writer([&state] { state.store(2); });
  writer.join();
  if (state.load() == 2) {
    int* p = nullptr;
    *p = 1;
  }
}

void store_while_running_then_join_bad() {
  std::atomic<int> state{0};
  std::thread writer([&state] { state.store(2); });
  state.store(1);
  writer.join();
  if (state.load() == 2) {
    int* p = nullptr;
    *p = 1;
  }
}

void default_constructed_then_join_bad() {
  std::atomic<int> state;
  std::thread writer([&state] { state.store(2); });
  state.store(1);
  writer.join();
  if (state.load() == 2) {
    int* p = nullptr;
    *p = 1;
  }
}

void pointer_capture_then_join_bad(std::atomic<int>* state) {
  state->store(1);
  std::thread writer([state] { state->store(2); });
  writer.join();
  if (state->load() == 2) {
    int* p = nullptr;
    *p = 1;
  }
}

void moved_thread_then_join_bad() {
  std::atomic<int> state{0};
  std::thread first([&state] { state.store(2); });
  state.store(1);
  std::thread second(std::move(first));
  second.join();
  if (state.load() == 2) {
    int* p = nullptr;
    *p = 1;
  }
}

struct Worker {
  std::atomic<int> state_;
  std::thread thread_;

  void member_then_join_bad() {
    state_.store(1);
    std::thread writer([this] { state_.store(2); });
    writer.join();
    if (state_.load() == 2) {
      int* p = nullptr;
      *p = 1;
    }
  }

  void assigned_thread_then_join_bad() {
    thread_ = std::thread([this] { state_.store(2); });
    state_.store(1);
    thread_.join();
    if (state_.load() == 2) {
      int* p = nullptr;
      *p = 1;
    }
  }
};

// An atomic the callable does not reach keeps its value.
void not_captured_ok() {
  std::atomic<int> state{0};
  state.store(1);
  std::thread other([] {});
  other.join();
  if (state.load() != 1) {
    int* p = nullptr;
    *p = 1;
  }
}

// An atomic the callable only reads keeps its value too.
void read_only_null_before_join_bad() {
  std::atomic<int*> ptr{nullptr};
  std::thread reader([&ptr] { (void)ptr.load(); });
  *ptr.load() = 1;
  reader.join();
}

void read_only_null_after_join_bad() {
  std::atomic<int*> ptr{nullptr};
  std::thread reader([&ptr] { (void)ptr.load(); });
  reader.join();
  *ptr.load() = 1;
}

// Other captures keep their previous treatment: the callable is not analysed
// for the resources it releases.
void FP_thread_closes_captured_fd(int src) {
  int fd = dup(src);
  if (fd < 0) {
    return;
  }
  std::thread closer([fd] { close(fd); });
  closer.join();
}

void thread_leaks_captured_fd_bad(int src) {
  int fd = dup(src);
  if (fd < 0) {
    return;
  }
  std::thread user([fd] { (void)write(fd, "x", 1); });
  user.join();
}

} // namespace thread_atomic
