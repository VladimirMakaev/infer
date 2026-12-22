/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <functional>
#include <memory>
#include <thread>
#include <utility>

namespace address_taken {

struct Item {
  int x;
};

void consume(int v);

// std::thread decay-copies its arguments and moves them into the parameter of
// its entry function, so a const reference would save no copy; the check only
// sees the function itself and reports it
void FP_thread_entry_ok(std::shared_ptr<Item> stop) {
  while (stop->x == 0) {
    consume(stop->x);
  }
}

void start_thread_with_moved_argument(std::shared_ptr<Item> flag) {
  std::thread t(FP_thread_entry_ok, std::move(flag));
  t.detach();
}

void start_thread_with_copied_argument(const std::shared_ptr<Item>& flag) {
  std::thread t(FP_thread_entry_ok, flag);
  t.join();
}

// also a thread entry, but the direct call copies its lvalue argument
int thread_and_direct_call_bad(std::shared_ptr<Item> p) { return p->x; }

int run_thread_and_direct_call(const std::shared_ptr<Item>& p) {
  std::thread t(thread_and_direct_call_bad, p);
  t.join();
  return thread_and_direct_call_bad(p);
}

// the call through the pointer copies its lvalue argument
int called_through_pointer_bad(std::shared_ptr<Item> p) { return p->x; }

int run_through_pointer(const std::shared_ptr<Item>& p) {
  auto callback = &called_through_pointer_bad;
  return callback(p);
}

// std::bind stores a copy and passes it as an lvalue on every invocation
int bound_bad(std::shared_ptr<Item> p) { return p->x; }

int run_bound(const std::shared_ptr<Item>& p) {
  auto callback = std::bind(bound_bad, p);
  return callback() + callback();
}

// only ever called, with a copy of the caller's pointer
int called_directly_bad(std::shared_ptr<Item> p) { return p->x; }

int run_direct(const std::shared_ptr<Item>& p) {
  return called_directly_bad(p);
}

} // namespace address_taken
