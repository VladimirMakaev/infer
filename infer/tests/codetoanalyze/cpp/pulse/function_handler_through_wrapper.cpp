/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A handler writes a local of its caller through a capture by reference. A known wrapper copies or
// moves the handler into a std::function of its own and gives that to a function without a summary,
// which may run the handler: the local is no longer known after the call. A copy has captures of
// its own, and destroying a std::function does not run its callable.
//
// The handlers are direct-initialized: in C++11 a copy-initialization makes a temporary
// std::function.

#include <cstdlib>
#include <functional>
#include <memory>

namespace function_handler_through_wrapper {

// a signature of its own: no other test instantiates the same std::function
using Handler = std::function<void(int*, int)>;

// no summary: may run the handler
void run_unknown(Handler&& handler);

int flag;

// known, never runs the handler (a body that does something, else the call is skipped)
void keep_known(Handler& handler) { flag = 1; }

void wrap_moved(Handler&& handler) {
  Handler wrapper([original = std::move(handler)](int* p, int n) { original(p, n); });
  run_unknown(std::move(wrapper));
}

void wrap_copied(const Handler& handler) {
  Handler wrapper([original = handler](int* p, int n) { original(p, n); });
  run_unknown(std::move(wrapper));
}

void wrap_assigned(Handler&& handler) {
  Handler original;
  original = std::move(handler);
  run_unknown(std::move(original));
}

void wrap_copy_assigned(const Handler& handler) {
  Handler original;
  original = handler;
  run_unknown(std::move(original));
}

void pass_known(Handler&& handler) { keep_known(handler); }

int named_handler_moved_into_wrapper_ok() {
  int* result = nullptr;
  Handler h([&result](int* p, int) { result = p; });
  wrap_moved(std::move(h));
  return *result;
}

int named_handler_copied_into_wrapper_ok() {
  int* result = nullptr;
  Handler h([&result](int* p, int) { result = p; });
  wrap_copied(h);
  return *result;
}

int named_handler_assigned_in_wrapper_ok() {
  int* result = nullptr;
  Handler h([&result](int* p, int) { result = p; });
  wrap_assigned(std::move(h));
  return *result;
}

int named_handler_copy_assigned_in_wrapper_ok() {
  int* result = nullptr;
  Handler h([&result](int* p, int) { result = p; });
  wrap_copy_assigned(h);
  return *result;
}

int temporary_handler_moved_into_wrapper_ok() {
  int* result = nullptr;
  wrap_moved([&result](int* p, int) { result = p; });
  return *result;
}

// a typed wrapper around an untyped one, as a task dispatcher does: the result is written by the
// handler inside the unknown call
struct Task {
  int result;
};

using RawHandler = std::function<void(const void*, std::shared_ptr<Task>&&)>;
using TypedHandler = std::function<void(std::shared_ptr<Task>&&)>;

void run_raw_unknown(RawHandler&& handler, std::unique_ptr<Task>&& task);

void run_typed(TypedHandler&& handler, std::unique_ptr<Task>&& task) {
  RawHandler wrapper([original = std::move(handler)](const void*, std::shared_ptr<Task>&& t) {
    original(std::move(t));
  });
  run_raw_unknown(std::move(wrapper), std::move(task));
}

std::shared_ptr<Task> request(std::unique_ptr<Task>&& task) {
  std::shared_ptr<Task> result;
  TypedHandler handler([&result](std::shared_ptr<Task>&& t) { result = std::move(t); });
  run_typed(std::move(handler), std::move(task));
  return result;
}

int task_result_from_typed_wrapper_ok() {
  return request(std::unique_ptr<Task>(new Task()))->result;
}

// the handler writes another local, or the wrapper never gives it to an unknown call

int handler_writes_other_local_bad() {
  int* result = nullptr;
  int* other = nullptr;
  Handler h([&other](int* p, int) { other = p; });
  wrap_moved(std::move(h));
  return *result;
}

int handler_kept_by_known_wrapper_bad() {
  int* result = nullptr;
  Handler h([&result](int* p, int) { result = p; });
  pass_known(std::move(h));
  return *result;
}

// destroying a std::function, or a copy of it, does not run the handler
int handler_destroyed_without_running_bad() {
  int* result = nullptr;
  {
    Handler h([&result](int* p, int) { result = p; });
  }
  return *result;
}

void wrap_kept_known(Handler&& handler) {
  Handler wrapper([original = std::move(handler)](int* p, int n) { original(p, n); });
  keep_known(wrapper);
}

int handler_destroyed_in_wrapper_bad() {
  int* result = nullptr;
  Handler h([&result](int* p, int) { result = p; });
  wrap_kept_known(std::move(h));
  return *result;
}

void destroy_copy(const Handler& handler) {
  Handler copy(handler);
  keep_known(copy);
}

int handler_copy_destroyed_bad() {
  int* result = nullptr;
  Handler h([&result](int* p, int) { result = p; });
  destroy_copy(h);
  return *result;
}

// an unknown call given a copy may write what the copy captures, not what the original captures
using Getter = std::function<int(int*, bool)>;

void take_unknown(Getter* getter);

void escape_heap_copy(const Getter& getter) {
  Getter* copy = new Getter(getter);
  take_unknown(copy);
}

int original_capture_after_copy_escapes_bad() {
  Getter getter([p = static_cast<int*>(nullptr)](int* data, bool set) mutable {
    if (set) {
      p = data;
      return 0;
    }
    return *p;
  });
  escape_heap_copy(getter);
  return getter(nullptr, false);
}

// an unknown call can only do what calling the handler does: read a capture, store null in it, or
// read through a captured pointer leaves the local null
int observed;

int handler_reads_capture_bad() {
  int* result = nullptr;
  Handler h([&result](int*, int) { observed = (result == nullptr); });
  wrap_moved(std::move(h));
  return *result;
}

int handler_stores_null_bad() {
  int* result = nullptr;
  Handler h([&result](int*, int) { result = nullptr; });
  wrap_moved(std::move(h));
  return *result;
}

int handler_reads_through_captured_pointer_bad() {
  int* result = nullptr;
  int** slot = &result;
  Handler h([slot](int*, int) { observed = (*slot == nullptr); });
  wrap_copy_assigned(h);
  return *result;
}

// a handler that only compares an allocation can neither free it nor hand it over
void handler_observes_allocation_by_value_bad() {
  int* allocation = static_cast<int*>(malloc(sizeof(int)));
  if (!allocation) {
    return;
  }
  Handler h([allocation](int*, int) { observed = (allocation != nullptr); });
  wrap_copied(h);
  h = nullptr;
}

void handler_observes_allocation_by_reference_bad() {
  int* allocation = static_cast<int*>(malloc(sizeof(int)));
  if (!allocation) {
    return;
  }
  Handler h([&allocation](int*, int) { observed = (allocation != nullptr); });
  wrap_moved(std::move(h));
  h = nullptr;
}

void allocation_observed_by_destroyed_handler_bad() {
  int* allocation = static_cast<int*>(malloc(sizeof(int)));
  if (!allocation) {
    return;
  }
  Handler h([allocation](int*, int) { observed = (allocation != nullptr); });
}

// a capture with a destructor of its own, here unknown: destroying the handler, even wrapped, may
// run it, so a local the handler captures is no longer known
struct Guard {
  int** slot;
  ~Guard();
};

int capture_with_destructor_ok() {
  int* result = nullptr;
  {
    Guard guard{nullptr};
    Handler h([&result, guard](int*, int) { observed = (result == nullptr); });
    Handler wrapper([h](int* p, int n) { h(p, n); });
  }
  return *result;
}

} // namespace function_handler_through_wrapper
