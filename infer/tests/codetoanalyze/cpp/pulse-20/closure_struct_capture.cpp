/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdio>
#include <memory>
#include <utility>

namespace closure_struct_capture {

void report_error();

// A scope guard: the closure is moved into a member and runs from the destructor.
template <typename F>
class Guard {
 public:
  explicit Guard(F&& fn) : dismissed_(false), function_(std::move(fn)) {}
  ~Guard() {
    if (!dismissed_) {
      function_();
    }
  }

 private:
  bool dismissed_;
  F function_;
};

template <typename F>
Guard<F> make_guard(F&& fn) {
  return Guard<F>(std::forward<F>(fn));
}

// A handle that is never null: its accessor reports a null target and carries on.
template <typename T>
class Handle {
 public:
  Handle(const Handle& other) : target_(other.target_) {}
  T* operator->() const {
    if (target_.get() == nullptr) {
      report_error();
    }
    return target_.get();
  }

 private:
  std::shared_ptr<T> target_;
};

struct Engine {
  void add_callback(void (*callback)(void*), void* data);
  void stop();
};

int run(Engine* engine);

struct Runner {
  Handle<Engine> handle_;
  Engine* raw_;

  // A struct captured by value reaches the closure as an object of its own, not as the copy of
  // [handle_]: the accessor's null branch is then taken on a target nothing constrains, and the
  // guard's destructor dereferences that null target.
  int FP_guard_uses_handle_captured_by_value_ok() {
    Engine* raw = raw_;
    auto guard = make_guard([&, handle = handle_]() {
      bool finished = false;
      handle->add_callback([](void* data) { *static_cast<bool*>(data) = true; }, &finished);
      if (!finished) {
        raw->stop();
      }
    });
    int result = run(raw);
    if (result == 0) {
      return 2;
    }
    handle_->stop();
    return result;
  }

  int guard_uses_pointer_captured_by_reference_ok() {
    Engine* raw = raw_;
    auto guard = make_guard([&]() {
      bool finished = false;
      raw->add_callback([](void* data) { *static_cast<bool*>(data) = true; }, &finished);
      if (!finished) {
        raw->stop();
      }
    });
    int result = run(raw);
    if (result == 0) {
      return 2;
    }
    return result;
  }
};

void pclose_null_in_guard_bad(const char* command) {
  FILE* pipe = popen(command, "r");
  auto guard = make_guard([&]() { pclose(pipe); });
}

struct Box {
  int* p;
};

// the closure does not see the fields of a struct captured by value
int FN_null_field_of_struct_captured_by_value_bad() {
  Box box{nullptr};
  auto read = [box]() { return *box.p; };
  return read();
}

int null_field_of_struct_captured_by_reference_bad() {
  Box box{nullptr};
  auto read = [&box]() { return *box.p; };
  return read();
}

} // namespace closure_struct_capture
