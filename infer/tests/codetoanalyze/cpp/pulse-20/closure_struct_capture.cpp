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

  // the closure holds a copy of [handle_]: the accessor of that copy checks the target of
  // [handle_], not an unrelated one, when the guard runs it on either return
  int guard_uses_handle_captured_by_value_ok() {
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

int null_field_of_struct_captured_by_value_bad() {
  Box box{nullptr};
  auto read = [box]() { return *box.p; };
  return read();
}

int null_field_of_struct_captured_by_reference_bad() {
  Box box{nullptr};
  auto read = [&box]() { return *box.p; };
  return read();
}

int null_field_of_struct_init_captured_bad() {
  Box box{nullptr};
  auto read = [copy = box]() { return *copy.p; };
  return read();
}

int null_field_of_referenced_struct_captured_by_value_bad(Box& box) {
  box.p = nullptr;
  auto read = [box]() { return *box.p; };
  return read();
}

// capturing a reference by value copies the object it refers to
int referenced_struct_changed_after_capture_ok(Box& box) {
  int x = 0;
  box.p = &x;
  auto read = [box]() { return *box.p; };
  box.p = nullptr;
  return read();
}

// a mutable closure changes its own copy
int mutable_closure_changes_its_copy_ok() {
  int x = 0;
  Box box{&x};
  auto clear = [box]() mutable { box.p = nullptr; };
  clear();
  return *box.p;
}

int null_field_through_closure_captured_by_value_bad() {
  Box box{nullptr};
  auto read = [box]() { return *box.p; };
  auto outer = [read]() { return read(); };
  return outer();
}

// the copy outlives the scope of the variable it was made from
auto make_reader(int* p) {
  Box box{p};
  return [box]() { return *box.p; };
}

auto make_init_reader(int* p) {
  return [box = Box{p}]() { return *box.p; };
}

int returned_closure_reads_its_copy_ok() {
  int x = 0;
  auto read = make_reader(&x);
  auto init_read = make_init_reader(&x);
  return read() + init_read();
}

int returned_closure_reads_null_copy_bad() {
  auto read = make_reader(nullptr);
  return read();
}

} // namespace closure_struct_capture
