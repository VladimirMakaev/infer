/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <memory>
#include <utility>

namespace init_capture_object {

void note_missing_target();

// runs its action when it goes out of scope
template <typename F>
class AtExit {
 public:
  explicit AtExit(F&& action) : cancelled_(false), action_(std::move(action)) {}
  AtExit(AtExit&& other) : cancelled_(other.cancelled_), action_(std::move(other.action_)) {
    other.cancelled_ = true;
  }
  ~AtExit() {
    if (!cancelled_) {
      action_();
    }
  }

 private:
  bool cancelled_;
  F action_;
};

template <typename F>
AtExit<F> at_exit(F&& action) {
  return AtExit<F>(std::forward<F>(action));
}

struct Target {
  void notify(int* slot);
};

// a copyable handle whose accessor tolerates a missing target
struct Handle {
  std::shared_ptr<Target> target;

  Target* get() const {
    if (target == nullptr) {
      note_missing_target();
    }
    return target.get();
  }
};

struct Box {
  int* p;
};

struct Client {
  Handle handle_;

  // the action reads its own copy of [handle_], whose target is known to be there
  int handle_init_captured_in_exit_action_ok(bool early) {
    if (handle_.target == nullptr) {
      return -1;
    }
    int slot = 0;
    auto action = at_exit([&, handle = handle_]() { handle.get()->notify(&slot); });
    if (early) {
      return 0;
    }
    return slot;
  }
};

int null_field_of_init_capture_bad() {
  Box box{nullptr};
  auto read = [copy = box]() { return *copy.p; };
  return read();
}

int null_field_of_init_capture_in_exit_action_bad() {
  int x = 0;
  auto action = at_exit([&, copy = Box{nullptr}]() { x = *copy.p; });
  return x;
}

int null_deref_in_init_captured_closure_bad() {
  int* p = nullptr;
  auto inner = [p]() { return *p; };
  auto outer = [f = inner]() { return f(); };
  return outer();
}

// the init-capture is a copy: changing its source afterwards does not change it
int source_changed_after_init_capture_ok() {
  int x = 0;
  Box box{&x};
  auto read = [copy = box]() { return *copy.p; };
  box.p = nullptr;
  return read();
}

// a mutable closure changes its own copy, not the source
int mutable_closure_changes_its_init_capture_ok() {
  int x = 0;
  Box box{&x};
  auto clear = [copy = box]() mutable { copy.p = nullptr; };
  clear();
  return *box.p;
}

#if __cplusplus >= 201402L
// the closure takes its copy along when it leaves the scope where the copy was made
auto make_reader(int* p) {
  return [copy = Box{p}]() { return *copy.p; };
}

int returned_closure_reads_its_init_capture_ok() {
  int x = 0;
  auto read = make_reader(&x);
  return read();
}

int returned_closure_reads_null_init_capture_bad() {
  auto read = make_reader(nullptr);
  return read();
}
#endif

int null_field_captured_by_reference_bad() {
  Box box{nullptr};
  auto read = [&box]() { return *box.p; };
  return read();
}

// an object captured by value without an initializer is not copied into the closure, whose body
// does not see its fields
int FN_null_field_captured_by_value_bad() {
  Box box{nullptr};
  auto read = [box]() { return *box.p; };
  return read();
}

} // namespace init_capture_object
