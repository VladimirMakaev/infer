/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// empty_guard.cpp's cases over header-free declarations, as in guard_entry_controls.cpp, and over
// std::timed_mutex, so that its instantiations differ from those of guard_entry_controls.cpp
namespace std {
struct __attribute__((capability("mutex"))) timed_mutex {
  void lock();
  void unlock();
};
template <class M>
struct unique_lock {
  unique_lock();
  explicit unique_lock(M&);
  unique_lock(unique_lock&&);
  ~unique_lock();
  void unlock();
};
template <class T>
T&& move(T& value) {
  return static_cast<T&&>(value);
}
template <class M>
struct lock_guard {
  explicit lock_guard(M&);
  ~lock_guard();
};
} // namespace std

namespace empty_guard_header_free {

class Counter {
  std::timed_mutex mutex_;
  int value_ = 0;

 public:
  void write_ok(int value) {
    std::lock_guard<std::timed_mutex> l(mutex_);
    value_ = value;
  }

  int read_ref_ok(std::unique_lock<std::timed_mutex>& guard) { return value_; }

  int read_value_ok(std::unique_lock<std::timed_mutex> guard) { return value_; }

  int empty_by_reference_bad() {
    std::unique_lock<std::timed_mutex> guard;
    return read_ref_ok(guard);
  }

  int empty_by_value_bad() {
    std::unique_lock<std::timed_mutex> guard;
    return read_value_ok(std::move(guard));
  }

  int prvalue_by_value_bad() { return read_value_ok(std::unique_lock<std::timed_mutex>()); }

  int held_by_value_ok() {
    std::unique_lock<std::timed_mutex> guard(mutex_);
    return read_value_ok(std::move(guard));
  }

  int empty_local_move_bad() {
    std::unique_lock<std::timed_mutex> empty;
    std::unique_lock<std::timed_mutex> moved(std::move(empty));
    return value_;
  }

  int outer_after_empty_move_ok() {
    std::lock_guard<std::timed_mutex> outer(mutex_);
    std::unique_lock<std::timed_mutex> empty;
    read_value_ok(std::move(empty));
    return value_;
  }
};

} // namespace empty_guard_header_free
