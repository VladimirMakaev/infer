/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// accesses made in a lambda that captures `this`, called where it is created;
// get_bad and Copyable::get_bad are the direct controls

#include <mutex>
#include <new>

namespace lambda_this {

template <class F>
void call_by_value(F f) {
  f();
}

template <class F>
void call_by_ref(F& f) {
  f();
}

class Counter {
 public:
  explicit Counter(int v) {
    [this, v] { value_ = v; }();
  }

  void set(int v) {
    std::lock_guard<std::mutex> guard(mu_);
    value_ = v;
  }

  int get_bad() { return value_; }

  int get_this_lambda_bad() {
    return [this] { return value_; }();
  }

  int get_ref_default_lambda_bad() {
    return [&] { return value_; }();
  }

  int get_copy_default_lambda_bad() {
    return [=] { return value_; }();
  }

  int get_named_lambda_bad() {
    auto read = [this] { return value_; };
    return read();
  }

  int get_nested_lambda_bad() {
    return [this] { return [this] { return value_; }(); }();
  }

  // only the receiver of a call to the lambda itself is the captured object: a
  // closure handed to another function stays a local there
  int FN_get_passed_by_value_bad() {
    int r = 0;
    call_by_value([this, &r] { r = value_; });
    return r;
  }

  int FN_get_passed_by_ref_bad() {
    int r = 0;
    auto read = [this, &r] { r = value_; };
    call_by_ref(read);
    return r;
  }

  int get_under_caller_lock_ok() {
    std::lock_guard<std::mutex> guard(mu_);
    return [this] { return value_; }();
  }

  int get_locked_in_lambda_ok() {
    return [this] {
      std::lock_guard<std::mutex> guard(mu_);
      return value_;
    }();
  }

  // race with set, but RacerD does not report unprotected writes in C++
  void FN_set_unlocked_bad(int v) { value_ = v; }

  void FN_set_unlocked_in_lambda_bad(int v) {
    [this, v] { value_ = v; }();
  }

  int local_object_ok() {
    Counter c(0);
    return [&c] { return c.value_; }();
  }

 private:
  std::mutex mu_;
  int value_ = 0;
};

// [*this] copies the object under its lock: the lambda reads its own copy
class Copyable {
 public:
  Copyable() = default;

  Copyable(const Copyable& other) {
    std::lock_guard<std::mutex> guard(other.mu_);
    value_ = other.value_;
  }

  void set(int v) {
    std::lock_guard<std::mutex> guard(mu_);
    value_ = v;
  }

  int get_bad() { return value_; }

  int get_copy_of_this_ok() {
    return [*this] { return value_; }();
  }

 private:
  mutable std::mutex mu_;
  int value_ = 0;
};

// the closure called is not the one built here: a nested call on another
// object rebuilds it in place, capturing that object
class RebuiltClosure {
 public:
  void set(int value) {
    std::lock_guard<std::mutex> guard(mutex_);
    value_ = value;
  }

  int read_rebuilt_receiver_ok(void* replace = nullptr) {
    auto read = [this] { return value_; };
    using Closure = decltype(read);
    if (replace) {
      auto* destination = static_cast<Closure*>(replace);
      destination->~Closure();
      ::new (destination) Closure(read);
      return 0;
    }
    RebuiltClosure other;
    other.read_rebuilt_receiver_ok(&read);
    return read();
  }

 private:
  std::mutex mutex_;
  int value_ = 0;
};

// the only lock of the class is taken in a lambda, which runs where it is
// called: the write is as concurrent as the locked write of DirectWriter
class LambdaWriter {
 public:
  void set(int v) {
    [this, v] {
      std::lock_guard<std::mutex> guard(mu_);
      value_ = v;
    }();
  }

  int get_bad() { return value_; }

 private:
  std::mutex mu_;
  int value_ = 0;
};

class DirectWriter {
 public:
  void set(int v) {
    std::lock_guard<std::mutex> guard(mu_);
    value_ = v;
  }

  int get_bad() { return value_; }

 private:
  std::mutex mu_;
  int value_ = 0;
};

// a lambda returning the captured `this` returns the caller's object;
// get_through_method_bad is the direct control
class Returns {
 public:
  void set(int v) {
    std::lock_guard<std::mutex> guard(mu_);
    value_ = v;
  }

  int get_through_method_bad() { return self()->value_; }

  int get_through_lambda_bad() {
    return [this] { return this; }()->value_;
  }

 private:
  Returns* self() { return this; }

  std::mutex mu_;
  int value_ = 0;
};

} // namespace lambda_this
