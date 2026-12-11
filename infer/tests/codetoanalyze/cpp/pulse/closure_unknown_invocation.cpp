/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Code without a summary can only call a lambda it is given, copy it or destroy it. It may call it
// during the call, keep it and call it at a later call, or never call it. So the call leads to two
// executions: one where the lambda was called, any number of times with any arguments, and one
// where it was not called yet, which a later call to code without a summary may still call. Each
// shape is given to the unknown code directly and through a wrapper that copies the std::function
// first.

#include <cstdlib>
#include <functional>
#include <memory>
#include <new>
#include <utility>

namespace closure_unknown_invocation {

// a signature of its own: no other test instantiates the same std::function
using Handler = std::function<void(int*, long)>;

// no summaries: may call the handler any number of times, now or at a later call
void run_unknown(Handler&& handler);
void store_unknown(const Handler& handler);
void decline_unknown(Handler&& handler);
void run_unknown_with(Handler&& handler, int** slot);
void run_kept_unknown();  // runs the handlers kept by earlier calls
void log_unknown();  // calls no handler
void poll_empty_unknown();  // calls no handler: nothing is pending

int observed;

void wrap_copy(const Handler& handler) {
  Handler copy(handler);
  run_unknown(std::move(copy));
}

void wrap_nested(Handler&& handler) {
  Handler wrapper(
      [original = std::move(handler)](int* p, long n) { original(p, n); });
  run_unknown(std::move(wrapper));
}

void wrap_copy_assigned(const Handler& handler) {
  Handler copy;
  copy = handler;
  run_unknown(std::move(copy));
}

void wrap_decline(const Handler& handler) {
  Handler copy(handler);
  decline_unknown(std::move(copy));
}

bool is_null(const int* pointer) { return pointer == nullptr; }

void clear(int*& slot) { slot = nullptr; }

// no call of the handler can make the local non-null, now or later

int writes_null_from_local_wrapped_bad() {
  int* result = nullptr;
  Handler handler([&result](int*, long) {
    int* zero = nullptr;
    result = zero;
  });
  wrap_copy(handler);
  run_kept_unknown();
  return *result;
}

int writes_null_from_local_direct_bad() {
  int* result = nullptr;
  Handler handler([&result](int*, long) {
    int* zero = nullptr;
    result = zero;
  });
  run_unknown(std::move(handler));
  return *result;
}

int writes_null_through_helper_wrapped_bad() {
  int* result = nullptr;
  Handler handler([&result](int*, long) { clear(result); });
  wrap_nested(std::move(handler));
  run_kept_unknown();
  return *result;
}

int writes_null_through_helper_direct_bad() {
  int* result = nullptr;
  Handler handler([&result](int*, long) { clear(result); });
  run_unknown(std::move(handler));
  return *result;
}

int reads_through_local_alias_wrapped_bad() {
  int* result = nullptr;
  int** slot = &result;
  Handler handler([slot](int*, long) {
    int** alias = slot;
    observed = (*alias == nullptr);
  });
  wrap_copy(handler);
  run_kept_unknown();
  return *result;
}

int reads_through_local_alias_direct_bad() {
  int* result = nullptr;
  int** slot = &result;
  Handler handler([slot](int*, long) {
    int** alias = slot;
    observed = (*alias == nullptr);
  });
  run_unknown(std::move(handler));
  return *result;
}

int reads_through_nested_lambda_wrapped_bad() {
  int* result = nullptr;
  int** slot = &result;
  Handler handler([slot](int*, long) {
    auto nested = [slot] { return *slot == nullptr; };
    observed = nested();
  });
  wrap_copy(handler);
  run_kept_unknown();
  return *result;
}

int reads_through_nested_lambda_direct_bad() {
  int* result = nullptr;
  int** slot = &result;
  Handler handler([slot](int*, long) {
    auto nested = [slot] { return *slot == nullptr; };
    observed = nested();
  });
  run_unknown(std::move(handler));
  return *result;
}

int reads_capture_copy_assigned_bad() {
  int* result = nullptr;
  Handler handler([&result](int*, long) { observed = (result == nullptr); });
  wrap_copy_assigned(handler);
  run_kept_unknown();
  return *result;
}

int reads_capture_by_const_reference_bad() {
  int* result = nullptr;
  Handler handler([&result](int*, long) { observed = (result == nullptr); });
  store_unknown(handler);
  run_kept_unknown();
  return *result;
}

int writes_other_local_wrapped_bad() {
  int* result = nullptr;
  int* other = nullptr;
  Handler handler([&other](int* p, long) { other = p; });
  wrap_copy(handler);
  run_kept_unknown();
  return *result;
}

int writes_other_local_direct_bad() {
  int* result = nullptr;
  int* other = nullptr;
  Handler handler([&other](int* p, long) { other = p; });
  run_unknown(std::move(handler));
  return *result;
}

// some call of the handler can make the local non-null

int writes_argument_direct_ok() {
  int* result = nullptr;
  Handler handler([&result](int* p, long) { result = p; });
  run_unknown(std::move(handler));
  return *result;
}

// the unknown code may keep the handler and call it later: before a later call, the local is
// still null where the handler was not called yet

int writes_argument_wrapped_read_first_bad() {
  int* result = nullptr;
  Handler handler([&result](int* p, long) { result = p; });
  wrap_copy(handler);
  return *result;
}

int writes_argument_by_const_reference_read_first_bad() {
  int* result = nullptr;
  Handler handler([&result](int* p, long) { result = p; });
  store_unknown(handler);
  return *result;
}

// creating or destroying an object does not call a kept handler
struct Resource {
  Resource();
  ~Resource();
};

int writes_argument_read_after_constructor_bad() {
  int* result = nullptr;
  Handler handler([&result](int* p, long) { result = p; });
  store_unknown(handler);
  Resource resource;
  return *result;
}

// a later call may call the kept handler

int writes_argument_wrapped_ok() {
  int* result = nullptr;
  Handler handler([&result](int* p, long) { result = p; });
  wrap_copy(handler);
  run_kept_unknown();
  return *result;
}

int writes_argument_nested_wrapper_ok() {
  int* result = nullptr;
  Handler handler([&result](int* p, long) { result = p; });
  wrap_nested(std::move(handler));
  run_kept_unknown();
  return *result;
}

int writes_argument_copy_assigned_ok() {
  int* result = nullptr;
  Handler handler([&result](int* p, long) { result = p; });
  wrap_copy_assigned(handler);
  run_kept_unknown();
  return *result;
}

int writes_through_nested_lambda_wrapped_ok() {
  int* result = nullptr;
  int** slot = &result;
  Handler handler([slot](int* p, long) {
    auto nested = [slot, p] { *slot = p; };
    nested();
  });
  wrap_copy(handler);
  run_kept_unknown();
  return *result;
}

int writes_argument_by_const_reference_ok() {
  int* result = nullptr;
  Handler handler([&result](int* p, long) { result = p; });
  store_unknown(handler);
  run_kept_unknown();
  return *result;
}

// a second call copies what the first one wrote
int repeated_calls_wrapped_ok() {
  int* a = nullptr;
  int* b = nullptr;
  Handler handler([&a, &b](int* p, long) {
    a = b;
    b = p;
  });
  wrap_copy(handler);
  run_kept_unknown();
  return *a;
}

int repeated_calls_direct_ok() {
  int* a = nullptr;
  int* b = nullptr;
  Handler handler([&a, &b](int* p, long) {
    a = b;
    b = p;
  });
  run_unknown(std::move(handler));
  return *a;
}

// handlers given to the same call may be called in any order: one enables the other
using Step = std::function<void()>;

void run_steps_unknown(Step&& first, Step&& second);

int step_enabled_by_later_argument_ok() {
  static int value = 1;
  int* result = nullptr;
  bool ready = false;
  Step use([&] {
    if (ready) {
      result = &value;
    }
  });
  Step enable([&] { ready = true; });
  run_steps_unknown(std::move(use), std::move(enable));
  return *result;
}

int step_enabled_by_earlier_argument_ok() {
  static int value = 1;
  int* result = nullptr;
  bool ready = false;
  Step use([&] {
    if (ready) {
      result = &value;
    }
  });
  Step enable([&] { ready = true; });
  run_steps_unknown(std::move(enable), std::move(use));
  return *result;
}

// A kept handler is assumed to run at the next call to code without a summary. That call may call
// nothing, or the unknown code may never call the handler: the local is then still null, and the
// read is a real null dereference that is not reported.

int FN_kept_handler_never_called_bad() {
  int* result = nullptr;
  Handler handler([&result](int* p, long) { result = p; });
  store_unknown(handler);
  log_unknown();
  return *result;
}

int FN_kept_handler_not_called_by_empty_poll_bad() {
  int* result = nullptr;
  Handler handler([&result](int* p, long) { result = p; });
  store_unknown(handler);
  poll_empty_unknown();
  return *result;
}

int FN_kept_handler_flag_still_unset_bad() {
  int* result = nullptr;
  bool called = false;
  Handler handler([&](int* p, long) {
    called = true;
    result = p;
  });
  store_unknown(handler);
  log_unknown();
  if (!called) {
    return *result;
  }
  return 0;
}

// the execution where the handler was called never takes the room of the others: with many calls,
// the null branch is still analyzed

int many_calls_null_branch_bad(bool safe) {
  int value = 1;
  int* result = nullptr;
  if (safe) {
    result = &value;
  }
  int calls = 0;
  Handler handler([&calls](int*, long) { ++calls; });
  store_unknown(handler);
  store_unknown(handler);
  store_unknown(handler);
  store_unknown(handler);
  store_unknown(handler);
  store_unknown(handler);
  return *result;
}

int dereference_after_many_calls(int* result) {
  int calls = 0;
  Handler handler([&calls](int*, long) { ++calls; });
  store_unknown(handler);
  store_unknown(handler);
  store_unknown(handler);
  store_unknown(handler);
  store_unknown(handler);
  store_unknown(handler);
  return *result;
}

int many_calls_in_callee_null_branch_bad(bool safe) {
  int value = 1;
  int* result = nullptr;
  if (safe) {
    result = &value;
  }
  return dereference_after_many_calls(result);
}

// nor when those executions are already stored at the head of a later loop: the path that ran the
// loop is still analyzed

int many_calls_then_loop_bad(int n) {
  int value = 1;
  int* result = &value;
  int calls = 0;
  Handler handler([&calls](int*, long) { ++calls; });
  store_unknown(handler);
  store_unknown(handler);
  store_unknown(handler);
  store_unknown(handler);
  store_unknown(handler);
  for (int i = 0; i < n; i++) {
    result = nullptr;
  }
  return *result;
}

void store_many_handlers() {
  int calls = 0;
  Handler handler([&calls](int*, long) { ++calls; });
  store_unknown(handler);
  store_unknown(handler);
  store_unknown(handler);
  store_unknown(handler);
  store_unknown(handler);
}

int many_calls_in_callee_then_loop_bad(int n) {
  int value = 1;
  int* result = &value;
  store_many_handlers();
  for (int i = 0; i < n; i++) {
    result = nullptr;
  }
  return *result;
}

int one_call_then_loop_bad(int n) {
  int value = 1;
  int* result = &value;
  int calls = 0;
  Handler handler([&calls](int*, long) { ++calls; });
  store_unknown(handler);
  for (int i = 0; i < n; i++) {
    result = nullptr;
  }
  return *result;
}

// a callee's handler holds a value the caller cannot see: the call keeps its usual effect

int initial_state_unknown();

void register_with_private_state(int*& slot) {
  int state = initial_state_unknown();
  Handler handler([&slot, state](int*, long) mutable {
    ++state;
    if (slot == nullptr) {
      observed = state;
    }
  });
  store_unknown(handler);
}

// the callee destroys its handler, which the unknown code got: the destructor keeps its usual
// effect, which forgets the local
int FN_private_capture_destroyed_in_callee_bad() {
  int* result = nullptr;
  register_with_private_state(result);
  return *result;
}

void register_with_private_state_then_clear(int*& slot) {
  register_with_private_state(slot);
  slot = nullptr;
}

int private_capture_then_cleared_bad() {
  static int value = 1;
  int* result = &value;
  register_with_private_state_then_clear(result);
  return *result;
}

// a handler given with another one whose summary is incomplete: the call keeps its usual effect for
// both, since the other one may enable this one

int step_enabled_by_incomplete_sibling_ok(int mode) {
  static int value = 1;
  int* result = nullptr;
  bool ready = false;
  Step use([&] {
    if (ready) {
      result = &value;
    }
  });
  Step enable([&ready, mode] {
    switch (mode) {
      case 0:
        ready = true;
        break;
      case 1:
        ready = mode > 0;
        break;
      case 2:
        ready = mode > 1;
        break;
      case 3:
        ready = mode > 2;
        break;
      case 4:
        ready = mode > 3;
        break;
      case 5:
        ready = mode > 4;
        break;
      case 6:
        ready = mode > 5;
        break;
      case 7:
        ready = mode > 6;
        break;
      case 8:
        ready = mode > 7;
        break;
      case 9:
        ready = mode > 8;
        break;
      case 10:
        ready = mode > 9;
        break;
      case 11:
        ready = mode > 10;
        break;
      case 12:
        ready = mode > 11;
        break;
      case 13:
        ready = mode > 12;
        break;
      case 14:
        ready = mode > 13;
        break;
      case 15:
        ready = mode > 14;
        break;
      case 16:
        ready = mode > 15;
        break;
      case 17:
        ready = mode > 16;
        break;
      case 18:
        ready = mode > 17;
        break;
      case 19:
        ready = mode > 18;
        break;
      case 20:
        ready = mode > 19;
        break;
      case 21:
        ready = mode > 20;
        break;
      case 22:
        ready = mode > 21;
        break;
      case 23:
        ready = mode > 22;
        break;
      case 24:
        ready = mode > 23;
        break;
      default:
        ready = true;
        break;
    }
  });
  run_steps_unknown(std::move(use), std::move(enable));
  return *result;
}

// the handler gives the address of the local to the unknown code
using Leaker = std::function<void(int***)>;

void run_leaker_unknown(Leaker&& leaker);

int gives_address_away_ok() {
  int* result = nullptr;
  Leaker leaker([&result](int*** out) { *out = &result; });
  run_leaker_unknown(std::move(leaker));
  return *result;
}

// the unknown code also gets the local itself
int local_also_given_directly_ok() {
  int* result = nullptr;
  Handler handler([&result](int*, long) { observed = (result == nullptr); });
  run_unknown_with(std::move(handler), &result);
  return *result;
}

// the unknown code may give the handler a pointer it got itself, here to the local
using Setter = std::function<void(int**)>;

void run_setter_unknown(Setter&& setter, int** const& slot);

int setter_argument_aliases_capture_ok() {
  static int value = 1;
  int* result = nullptr;
  int** slot = &result;
  Setter setter([&result](int** out) {
    if (out) {
      *out = &value;
    } else {
      observed = (result == nullptr);
    }
  });
  run_setter_unknown(std::move(setter), slot);
  return *result;
}

// a typed wrapper over an untyped one: the result is written by the handler inside the unknown
// call, or at the check that follows it
struct Task {
  int result;
};

using RawHandler = std::function<void(const void*, std::shared_ptr<Task>&&)>;
using TypedHandler = std::function<void(std::shared_ptr<Task>&&)>;

void run_raw_unknown(RawHandler&& handler, std::unique_ptr<Task>&& task);
void check_unknown(bool unique);

void run_typed(TypedHandler&& handler, std::unique_ptr<Task>&& task) {
  RawHandler wrapper(
      [original = std::move(handler)](const void*, std::shared_ptr<Task>&& t) {
        original(std::move(t));
      });
  run_raw_unknown(std::move(wrapper), std::move(task));
}

std::shared_ptr<Task> request(std::unique_ptr<Task>&& task) {
  std::shared_ptr<Task> result;
  TypedHandler handler(
      [&result](std::shared_ptr<Task>&& t) { result = std::move(t); });
  run_typed(std::move(handler), std::move(task));
  check_unknown(result.use_count() == 1);
  return result;
}

int task_result_from_typed_wrapper_ok() {
  return request(std::unique_ptr<Task>(new Task()))->result;
}

// allocations: a call that only compares the pointer neither frees it nor hands it over

void allocation_compared_by_helper_wrapped_bad() {
  int* allocation = static_cast<int*>(std::malloc(sizeof(int)));
  if (!allocation) {
    return;
  }
  Handler handler(
      [allocation](int*, long) { observed = is_null(allocation); });
  wrap_copy(handler);
  handler = nullptr;
}

void allocation_compared_by_helper_direct_bad() {
  int* allocation = static_cast<int*>(std::malloc(sizeof(int)));
  if (!allocation) {
    return;
  }
  Handler handler(
      [allocation](int*, long) { observed = is_null(allocation); });
  run_unknown(std::move(handler));
}

void allocation_compared_through_alias_wrapped_bad() {
  int* allocation = static_cast<int*>(std::malloc(sizeof(int)));
  if (!allocation) {
    return;
  }
  Handler handler([allocation](int*, long) {
    int* alias = allocation;
    observed = (alias == nullptr);
  });
  wrap_copy(handler);
  handler = nullptr;
}

void allocation_compared_through_alias_direct_bad() {
  int* allocation = static_cast<int*>(std::malloc(sizeof(int)));
  if (!allocation) {
    return;
  }
  Handler handler([allocation](int*, long) {
    int* alias = allocation;
    observed = (alias == nullptr);
  });
  run_unknown(std::move(handler));
}

void allocation_freed_by_call_direct_ok() {
  int* allocation = static_cast<int*>(std::malloc(sizeof(int)));
  if (!allocation) {
    return;
  }
  Handler handler([allocation](int*, long) { std::free(allocation); });
  run_unknown(std::move(handler));
}

// the unknown code may destroy its copy without calling it: the allocation is lost with the
// original handler
void allocation_freed_by_declined_copy_bad() {
  int* allocation = static_cast<int*>(std::malloc(sizeof(int)));
  if (!allocation) {
    return;
  }
  Handler handler([allocation](int*, long) { std::free(allocation); });
  wrap_decline(handler);
  handler = nullptr;
}

// destroying a handler never calls it

void allocation_freed_only_by_call_never_made_bad() {
  int* allocation = static_cast<int*>(std::malloc(sizeof(int)));
  if (!allocation) {
    return;
  }
  Handler handler([allocation](int*, long) { std::free(allocation); });
}

void allocation_in_handler_destroyed_explicitly_bad() {
  int* allocation = static_cast<int*>(std::malloc(sizeof(int)));
  if (!allocation) {
    return;
  }
  Handler handler([allocation](int*, long) { std::free(allocation); });
  handler.~Handler();
  new (&handler) Handler();
}

int handler_destroyed_without_call_bad() {
  int* result = nullptr;
  {
    Handler handler([&result](int* p, long) { result = p; });
  }
  return *result;
}

// copies are independent: a call of one copy never writes the captures by value of another

void destroy_copy(const Handler& handler) {
  Handler copy(handler);
  observed = 1;
}

int copy_destroyed_bad() {
  int* result = nullptr;
  Handler handler([&result](int* p, long) { result = p; });
  destroy_copy(handler);
  return *result;
}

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

// the handler's summary does not hold every disjunct: the call keeps its usual effect, which
// comes before what the wrapper does after the call
using Switcher = std::function<void(int)>;

void skip_switcher_unknown(Switcher& switcher);

void skip_then_clear(Switcher& switcher, int*& result) {
  skip_switcher_unknown(switcher);
  result = nullptr;
}

int cleared_after_unknown_call_bad() {
  static int value = 1;
  int* result = &value;
  Switcher switcher([&result](int n) {
    switch (n) {
      case 0:
        *result = 0;
        break;
      case 1:
        *result = 1;
        break;
      case 2:
        *result = 2;
        break;
      case 3:
        *result = 3;
        break;
      case 4:
        *result = 4;
        break;
      case 5:
        *result = 5;
        break;
      case 6:
        *result = 6;
        break;
      case 7:
        *result = 7;
        break;
      case 8:
        *result = 8;
        break;
      case 9:
        *result = 9;
        break;
      case 10:
        *result = 10;
        break;
      case 11:
        *result = 11;
        break;
      case 12:
        *result = 12;
        break;
      case 13:
        *result = 13;
        break;
      case 14:
        *result = 14;
        break;
      case 15:
        *result = 15;
        break;
      case 16:
        *result = 16;
        break;
      case 17:
        *result = 17;
        break;
      case 18:
        *result = 18;
        break;
      case 19:
        *result = 19;
        break;
      case 20:
        *result = 20;
        break;
      case 21:
        *result = 21;
        break;
      case 22:
        *result = 22;
        break;
      case 23:
        *result = 23;
        break;
      case 24:
        *result = 24;
        break;
      default:
        *result = 25;
        break;
    }
  });
  skip_then_clear(switcher, result);
  return *result;
}

// a capture whose copy constructor is user-provided: copying the handler runs it, so the call
// keeps its usual effect, which forgets the local
struct Counted {
  int* count;
  explicit Counted(int* c) : count(c) {}
  Counted(const Counted& other) : count(other.count) { ++*count; }
};

int FN_class_capture_reads_only_bad() {
  int copies = 0;
  int* result = nullptr;
  Counted counted(&copies);
  Handler handler(
      [counted, &result](int*, long) { observed = (result == nullptr); });
  run_unknown(std::move(handler));
  return *result;
}

// the unknown code may copy the handler, which runs the copy constructor of the capture, which
// writes the local: the call keeps its usual effect, which does not run it
struct WritesOnCopy {
  int*& result;
  static int value;
  explicit WritesOnCopy(int*& r) : result(r) {}
  WritesOnCopy(const WritesOnCopy& other) : result(other.result) {
    result = &value;
  }
};

int WritesOnCopy::value = 1;

void copy_unknown(Handler&& handler);

int FP_class_capture_copy_constructor_writes_ok() {
  int* result = nullptr;
  WritesOnCopy writes_on_copy(result);
  Handler handler([writes_on_copy](int*, long) {});
  result = nullptr;
  copy_unknown(std::move(handler));
  return *result;
}

// an executor without a summary may run the handler after the read, which is then a null
// dereference: where the handler, moved into the call, was not called yet, the call has its usual
// effect, which forgets the local, so nothing is reported
int FN_async_writer_read_before_wait_bad() {
  int* result = nullptr;
  Handler handler([&result](int* p, long) { result = p; });
  run_unknown(std::move(handler));
  return *result;
}

} // namespace closure_unknown_invocation
