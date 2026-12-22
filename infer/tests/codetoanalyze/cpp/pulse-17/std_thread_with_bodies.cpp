/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A std::thread with bodies, as a translated standard library has them: the analysis must keep
// using them, so other members such as get_id() still agree and the copies the constructor makes
// on the calling thread still happen. No file of this suite includes <thread>, so this class does
// not meet the library's in one type environment.

#include <string>

namespace std_thread_with_bodies_detail {

template <class T>
struct plain {
  typedef T type;
};
template <class T>
struct plain<T&> {
  typedef T type;
};
template <class T>
struct plain<T&&> {
  typedef T type;
};

struct StateBase {
  virtual ~StateBase() {}
  virtual void run() = 0;
};

template <class F>
struct State : StateBase {
  explicit State(F&& f) : f_(static_cast<F&&>(f)) {}
  void run() override { f_(); }
  typename plain<F>::type f_;
};

template <class F, class A>
struct StateWithArg : StateBase {
  StateWithArg(F&& f, A&& a) : f_(static_cast<F&&>(f)), a_(static_cast<A&&>(a)) {}
  void run() override { f_(static_cast<typename plain<A>::type&&>(a_)); }
  typename plain<F>::type f_;
  typename plain<A>::type a_;
};

// the state handed to the thread being started
StateBase* started_state;

// starts a thread on [started_state]: no body, as in the library; the calling thread does not
// touch the state again
unsigned long start_native();

inline unsigned long start(StateBase* state) {
  started_state = state;
  return start_native();
}

} // namespace std_thread_with_bodies_detail

namespace std {

class thread {
 public:
  class id {
   public:
    id() noexcept : handle_(0) {}
    explicit id(unsigned long handle) noexcept : handle_(handle) {}
    friend bool operator==(id a, id b) noexcept { return a.handle_ == b.handle_; }
    friend bool operator!=(id a, id b) noexcept { return a.handle_ != b.handle_; }

   private:
    unsigned long handle_;
  };

  thread() noexcept {}

  // the callable and the argument are copied or moved on the calling thread, as in the library
  template <class F>
  explicit thread(F&& f) {
    using namespace std_thread_with_bodies_detail;
    id_ = id(start(new State<F>(static_cast<F&&>(f))));
  }

  template <class F, class A>
  thread(F&& f, A&& a) {
    using namespace std_thread_with_bodies_detail;
    id_ = id(start(new StateWithArg<F, A>(static_cast<F&&>(f), static_cast<A&&>(a))));
  }

  thread(thread&& other) noexcept { swap(other); }

  thread& operator=(thread&& other) noexcept {
    swap(other);
    return *this;
  }

  void swap(thread& other) noexcept {
    id tmp = id_;
    id_ = other.id_;
    other.id_ = tmp;
  }

  bool joinable() const noexcept { return id_ != id(); }

  id get_id() const noexcept { return id_; }

  void join();

  void detach();

 private:
  id id_;
};

} // namespace std

namespace std_thread_with_bodies {

// the copies keep no pointer to the caller's variable: only the copying itself writes it
struct CopyRunner {
  int** out;
  explicit CopyRunner(int** out) : out(out) {}
  CopyRunner(const CopyRunner& other) : out(nullptr) { *other.out = nullptr; }
  void operator()() const {}
};

// the callable is copied on the calling thread before the constructor returns
int callable_copy_writes_null_bad() {
  int local = 3;
  int* p = &local;
  CopyRunner runner(&p);
  std::thread worker(runner);
  worker.join();
  return *p;
}

struct MoveRunner {
  int** out;
  explicit MoveRunner(int** out) : out(out) {}
  MoveRunner(MoveRunner&& other) : out(nullptr) { *other.out = nullptr; }
  void operator()() const {}
};

int callable_move_writes_null_bad() {
  int local = 3;
  int* p = &local;
  MoveRunner runner(&p);
  std::thread worker(static_cast<MoveRunner&&>(runner));
  worker.join();
  return *p;
}

struct Arg {
  int** out;
  explicit Arg(int** out) : out(out) {}
  Arg(Arg&& other) : out(nullptr) { *other.out = nullptr; }
};

int argument_move_writes_null_bad() {
  int local = 3;
  int* p = &local;
  Arg arg(&p);
  std::thread worker([](Arg&&) {}, static_cast<Arg&&>(arg));
  worker.join();
  return *p;
}

struct ReadingRunner {
  int* source;
  int* destination;
  ReadingRunner(int* source, int* destination)
      : source(source), destination(destination) {}
  ReadingRunner(const ReadingRunner& other) : source(nullptr), destination(nullptr) {
    *other.destination = *other.source;
  }
  void operator()() const {}
};

// the copy of the callable reads the caller's uninitialized variable
int callable_copy_reads_uninitialized_bad() {
  int value;
  int destination = 0;
  ReadingRunner runner(&value, &destination);
  std::thread worker(runner);
  worker.join();
  return destination;
}

// the new thread gets a pointer to the variable but does not write it
int pointer_argument_then_read_uninitialized_bad() {
  int value;
  std::thread worker([](int*) {}, &value);
  worker.join();
  return value;
}

int pointer_argument_then_read_initialized_ok() {
  int value = 1;
  std::thread worker([](int*) {}, &value);
  worker.join();
  return value;
}

// constructing a thread does not make the analysis forget what it knows about strings
int equal_strings_after_default_thread_ok() {
  std::string a("abc");
  std::string b(a);
  std::thread unused;
  if (!(a == b)) {
    int* p = nullptr;
    return *p;
  }
  b.push_back('d');
  return 0;
}

int default_empty_id_ok() {
  std::thread worker;
  if (worker.get_id() != std::thread::id()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int moved_from_empty_id_ok() {
  std::thread src([] {});
  std::thread dst(static_cast<std::thread&&>(src));
  dst.join();
  if (src.get_id() != std::thread::id()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int swapped_out_empty_id_ok() {
  std::thread src([] {});
  std::thread dst;
  src.swap(dst);
  dst.join();
  if (src.get_id() != std::thread::id()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int move_assignment_returns_destination_ok() {
  std::thread src;
  std::thread dst;
  std::thread& result = (dst = static_cast<std::thread&&>(src));
  if (&result != &dst) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int moved_from_not_joinable_ok() {
  std::thread src([] {});
  std::thread dst(static_cast<std::thread&&>(src));
  dst.join();
  if (src.joinable()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int default_id_is_empty_bad() {
  std::thread worker;
  if (worker.get_id() == std::thread::id()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

} // namespace std_thread_with_bodies
