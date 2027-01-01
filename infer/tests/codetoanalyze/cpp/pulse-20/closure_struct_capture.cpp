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

  // The init-capture is the closure's own copy of [handle_], so the accessor's null branch is
  // constrained by the target [handle_] holds and the guard's destructor dereferences nothing null.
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

// FN: a struct captured by value without an initializer is read as if the variable held a
// reference, so the closure does not see its fields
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

// FP: capturing a reference by value copies the object it refers to, but the closure shares the
// object, so it sees the field cleared after the capture
int FP_referenced_struct_changed_after_capture_ok(Box& box) {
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

// FN: as for a struct captured by value without an initializer
int FN_null_field_through_closure_captured_by_value_bad() {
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

// FN: [make_reader] captures its struct by value without an initializer
int FN_returned_closure_reads_null_copy_bad() {
  auto read = make_reader(nullptr);
  return read();
}

// FP: copies of a closure share the objects it captured by value, so clearing the field of
// [first]'s copy clears the field [second] reads
int FP_copied_closure_keeps_its_own_field_ok() {
  int value = 1;
  Box box{&value};
  auto first = [box](bool clear) mutable {
    if (clear) {
      box.p = nullptr;
      return 0;
    }
    return *box.p;
  };
  auto second = first;
  first(true);
  return second(false);
}

// FN: copies of a closure share the objects it captured by value, so setting the field of
// [first]'s copy sets the field [second] reads
int FN_copied_closure_keeps_its_own_null_field_bad() {
  int value = 1;
  Box box{nullptr};
  auto first = [box](int* reset) mutable {
    if (reset) {
      box.p = reset;
      return 0;
    }
    return *box.p;
  };
  auto second = first;
  first(&value);
  return second(nullptr);
}

// clears the pointer it is copied from and puts it back when destroyed
struct Restore {
  int** slot;
  int* saved;

  explicit Restore(int*& value) : slot(&value), saved(value) {}
  Restore(const Restore& other) : slot(other.slot), saved(*slot) { *slot = nullptr; }
  ~Restore() { *slot = saved; }
};

// the copy in the closure is destroyed with the closure, which puts [p] back
int capture_destructor_restores_pointer_ok() {
  int value = 1;
  int* p = &value;
  Restore original(p);
  {
    auto job = [original]() { return 0; };
    job();
  }
  return *p;
}

// FP: nothing destroys an init-capture, so [p] is not put back
int FP_init_capture_destructor_restores_pointer_ok() {
  int value = 1;
  int* p = &value;
  Restore original(p);
  {
    auto job = [copy = original]() { return 0; };
    job();
  }
  return *p;
}

// points the pointer it is copied from to a fallback and puts it back when destroyed
struct Fill {
  int** slot;
  int* fallback;
  int* saved;

  Fill(int*& value, int& live) : slot(&value), fallback(&live), saved(value) {}
  Fill(const Fill& other) : slot(other.slot), fallback(other.fallback), saved(*slot) {
    *slot = fallback;
  }
  ~Fill() { *slot = saved; }
};

int capture_destructor_restores_null_bad() {
  int value = 1;
  int* p = nullptr;
  Fill original(p, value);
  {
    auto job = [original]() { return 0; };
    job();
  }
  return *p;
}

// FN: nothing destroys an init-capture, so [p] keeps the fallback
int FN_init_capture_destructor_restores_null_bad() {
  int value = 1;
  int* p = nullptr;
  Fill original(p, value);
  {
    auto job = [copy = original]() { return 0; };
    job();
  }
  return *p;
}

// owns a heap cell: copying allocates another one, destroying frees it
struct Cell {
  int* data;

  Cell() : data(new int(0)) {}
  Cell(const Cell& other) : data(new int(*other.data)) {}
  ~Cell() { delete data; }
};

// the copy in the closure frees its cell when the closure is destroyed
int cell_captured_by_value_not_leaked_ok() {
  Cell cell;
  auto read = [cell]() { return *cell.data; };
  return read();
}

} // namespace closure_struct_capture
