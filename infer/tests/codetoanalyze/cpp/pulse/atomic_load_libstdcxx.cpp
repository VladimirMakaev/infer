/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Mirrors how libstdc++ declares std::atomic and std::thread when its bodies are not translated,
// as with a skipped header: bool, pointers and the primary template declare load() themselves,
// where the integral specialisations inherit it from std::__atomic_base. Do not include C++
// standard headers, and do not define these members: atomic_load_libstdcxx_translated.cpp is the
// translated counterpart.
namespace std {

typedef enum memory_order {
  memory_order_relaxed,
  memory_order_consume,
  memory_order_acquire,
  memory_order_release,
  memory_order_acq_rel,
  memory_order_seq_cst
} memory_order;

template <typename _ITp>
struct __atomic_base {
  _ITp _M_i;
};

template <typename _Tp>
struct atomic {
  atomic() noexcept = default;
  atomic(_Tp __i) noexcept;
  _Tp load(memory_order __m = memory_order_seq_cst) const noexcept;
  void store(_Tp __i, memory_order __m = memory_order_seq_cst) noexcept;
  _Tp _M_i;
};

template <>
struct atomic<bool> {
  atomic() noexcept = default;
  atomic(bool __i) noexcept;
  bool load(memory_order __m = memory_order_seq_cst) const noexcept;
  bool load(memory_order __m = memory_order_seq_cst) const volatile noexcept;
  void store(bool __i, memory_order __m = memory_order_seq_cst) noexcept;
  __atomic_base<bool> _M_base;
};

template <typename _Tp>
struct atomic<_Tp*> {
  atomic() noexcept = default;
  atomic(_Tp* __p) noexcept;
  _Tp* load(memory_order __m = memory_order_seq_cst) const noexcept;
  void store(_Tp* __p, memory_order __m = memory_order_seq_cst) noexcept;
  __atomic_base<_Tp*> _M_b;
};

struct thread {
  template <typename _Callable>
  explicit thread(_Callable&& __f);
  ~thread();
  void join();
  void detach();
};

} // namespace std

namespace atomic_load_libstdcxx {

void bool_load_stored_true_ok() {
  std::atomic<bool> flag{true};
  int* p = nullptr;
  if (!flag.load()) {
    *p = 42;
  }
}

void bool_load_stored_true_bad() {
  std::atomic<bool> flag{true};
  int* p = nullptr;
  if (flag.load()) {
    *p = 42;
  }
}

void bool_load_with_memory_order_ok() {
  std::atomic<bool> flag{false};
  int* p = nullptr;
  if (flag.load(std::memory_order_acquire) ||
      flag.load(std::memory_order_relaxed)) {
    *p = 42;
  }
}

void volatile_bool_load_ok() {
  volatile std::atomic<bool> flag{false};
  int* p = nullptr;
  if (flag.load()) {
    *p = 42;
  }
}

void pointer_load_stored_null_bad() {
  std::atomic<int*> ptr{nullptr};
  *ptr.load() = 42;
}

void pointer_load_stored_address_ok() {
  int x = 0;
  std::atomic<int*> ptr{&x};
  int* p = nullptr;
  if (ptr.load() != &x) {
    *p = 42;
  }
  *ptr.load(std::memory_order_acquire) = 42;
}

enum class State { Idle, Running };

void enum_load_stored_value_ok() {
  std::atomic<State> state{State::Running};
  int* p = nullptr;
  if (state.load() != State::Running) {
    *p = 42;
  }
}

void enum_load_stored_value_bad() {
  std::atomic<State> state{State::Running};
  int* p = nullptr;
  if (state.load() == State::Running) {
    *p = 42;
  }
}

// the stored value is used only for a local atomic of the loading procedure, so a getter cannot
// see it
bool get_flag(const std::atomic<bool>& flag) { return flag.load(); }

int* get_pointer(const std::atomic<int*>& ptr) {
  return ptr.load(std::memory_order_acquire);
}

void FP_interproc_bool_load_ok() {
  std::atomic<bool> flag{true};
  int* p = nullptr;
  if (!get_flag(flag)) {
    *p = 42;
  }
}

void interproc_bool_load_bad() {
  std::atomic<bool> flag{true};
  int* p = nullptr;
  if (get_flag(flag)) {
    *p = 42;
  }
}

void FN_interproc_pointer_load_null_bad() {
  std::atomic<int*> ptr{nullptr};
  *get_pointer(ptr) = 42;
}

// a named callable rather than a lambda, so that the undefined thread constructor can be used
struct SetFlag {
  std::atomic<bool>* flag;
  void operator()() const { flag->store(true); }
};

// the writer may run before the load: the value from the constructor is not used
void joined_writer_bad() {
  std::atomic<bool> flag{false};
  std::thread writer(SetFlag{&flag});
  writer.join();
  int* p = nullptr;
  if (flag.load()) {
    *p = 42;
  }
}

// the getter's load must not take the caller's stale value either
void joined_writer_then_getter_bad() {
  std::atomic<bool> flag{false};
  std::thread writer(SetFlag{&flag});
  writer.join();
  int* p = nullptr;
  if (get_flag(flag)) {
    *p = 42;
  }
}

struct Publisher {
  explicit Publisher(std::atomic<bool>& flag);
  void run();
};

void unknown_constructor_keeps_address_bad() {
  std::atomic<bool> flag{false};
  Publisher publisher(flag);
  publisher.run();
  int* p = nullptr;
  if (flag.load()) {
    *p = 42;
  }
}

void start_writer(std::atomic<bool>& flag) {
  std::thread writer(SetFlag{&flag});
  writer.detach();
}

void callee_starts_writer_bad() {
  std::atomic<bool> flag{false};
  start_writer(flag);
  int* p = nullptr;
  if (flag.load()) {
    *p = 42;
  }
}

std::atomic<bool>* published_flag;

void run_publishers();

void address_held_in_memory_bad() {
  std::atomic<bool> flag{false};
  published_flag = &flag;
  run_publishers();
  int* p = nullptr;
  if (flag.load()) {
    *p = 42;
  }
  published_flag = nullptr;
}

// an escape counts even when it is undone before the load: the unknown call may have stored
// through the published address, or started a thread that does
void unpublished_before_load_bad() {
  std::atomic<bool> flag{false};
  published_flag = &flag;
  run_publishers();
  published_flag = nullptr;
  int* p = nullptr;
  if (flag.load()) {
    *p = 42;
  }
}

void publish_while_running(std::atomic<bool>& flag) {
  published_flag = &flag;
  run_publishers();
  published_flag = nullptr;
}

void callee_publishes_then_unpublishes_bad() {
  std::atomic<bool> flag{false};
  publish_while_running(flag);
  int* p = nullptr;
  if (flag.load()) {
    *p = 42;
  }
}

struct Registration {
  explicit Registration(std::atomic<bool>* flag) { published_flag = flag; }
  ~Registration() { published_flag = nullptr; }
};

void registration_scope_bad() {
  std::atomic<bool> cancelled{false};
  {
    Registration registration(&cancelled);
    run_publishers();
  }
  int* p = nullptr;
  if (cancelled.load()) {
    *p = 42;
  }
}

void indirect_call_after_publication_bad(void (*run)(int)) {
  std::atomic<bool> flag{false};
  published_flag = &flag;
  run(1);
  published_flag = nullptr;
  int* p = nullptr;
  if (flag.load()) {
    *p = 42;
  }
}

// any code can store to a global
std::atomic<bool> global_flag{false};

void global_load_bad() {
  int* p = nullptr;
  if (global_flag.load()) {
    *p = 42;
  }
}

// the address of flag is never taken, so no other code can reach the atomic
void load_after_call_without_arguments_ok() {
  std::atomic<bool> flag{true};
  run_publishers();
  int* p = nullptr;
  if (!flag.load()) {
    *p = 42;
  }
}

// store() is not modelled for these specialisations, so it forgets the stored value: the load
// after it must not return the value from before the store
void bool_load_after_store_bad() {
  std::atomic<bool> flag{false};
  flag.store(true);
  int* p = nullptr;
  if (flag.load()) {
    *p = 42;
  }
}

int* unknown_pointer();

void loaded_unknown_pointer_can_be_null_bad() {
  int x = 0;
  std::atomic<int*> ptr{&x};
  ptr.store(unknown_pointer());
  if (ptr.load() == nullptr) {
    int* p = nullptr;
    *p = 42;
  }
}

void load_from_deleted_atomic_bad() {
  std::atomic<bool>* flag = new std::atomic<bool>(true);
  delete flag;
  flag->load();
}

void load_deleted_pointee_bad() {
  int* x = new int(0);
  std::atomic<int*> ptr{x};
  delete x;
  *ptr.load() = 42;
}

void delete_loaded_pointer_ok() {
  std::atomic<int*> ptr{new int(0)};
  delete ptr.load();
}

// the load returns what the atomic holds and allocates nothing
void load_allocates_nothing_ok(const std::atomic<int*>& ptr) { ptr.load(); }

// a trivially default-constructed atomic holds no known value, so null stays possible
void uninitialized_pointer_load_can_be_null_bad() {
  std::atomic<int*> ptr;
  if (ptr.load() == nullptr) {
    int* p = nullptr;
    *p = 42;
  }
}

// a struct comes back through a hidden argument, so its load stays an unknown call
struct Pair {
  int* first;
  int* second;
};

Pair load_pair(const std::atomic<Pair>& pair) { return pair.load(); }

int* struct_load_field_ok(const std::atomic<Pair>& pair) {
  return load_pair(pair).first;
}

// the null pointer stored in the struct is not seen through the unknown load
void FN_struct_load_stored_null_bad() {
  std::atomic<Pair> pair{Pair{nullptr, nullptr}};
  *pair.load().first = 42;
}

} // namespace atomic_load_libstdcxx
