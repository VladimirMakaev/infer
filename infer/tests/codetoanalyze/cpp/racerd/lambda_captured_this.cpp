/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <condition_variable>
#include <functional>
#include <mutex>
#include <new>
#include <utility>
#include <vector>

// What a lambda reads or writes through the [this] it captures belongs to the enclosing object,
// and happens in whatever calls the lambda: it is reported at that caller, with its locks. The
// templates below stand in for library ones such as std::for_each and the predicate overload of
// std::condition_variable::wait, whose bodies are not translated here.
namespace lambda_captured_this {

template <typename F>
int run(F f) {
  return f();
}

template <typename F>
void for_each_item(const std::vector<int>& items, F f) {
  for (int item : items) {
    f(item);
  }
}

class Counter {
 public:
  void set(int v) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = v;
  }

  // control: the same unlocked read without a lambda
  int read_bad() { return value_; }

  int read_in_lambda_bad() {
    auto get = [this]() { return value_; };
    return get();
  }

  int read_in_reference_capture_lambda_bad() {
    auto get = [&]() { return value_; };
    return get();
  }

  int read_in_copy_capture_lambda_bad() {
    auto get = [=]() { return value_; };
    return get();
  }

  int read_in_lambda_under_lock_ok() {
    std::lock_guard<std::mutex> lock(mutex_);
    auto get = [this]() { return value_; };
    return get();
  }

  int read_through_template_bad() {
    return run([this]() { return value_; });
  }

  int read_through_template_under_lock_ok() {
    std::lock_guard<std::mutex> lock(mutex_);
    return run([this]() { return value_; });
  }

  int read_through_locking_member_ok() {
    return with_lock([this]() { return value_; });
  }

  int read_in_nested_lambda_bad() {
    auto outer = [this]() {
      auto inner = [this]() { return value_; };
      return inner();
    };
    return outer();
  }

  int sum_bad(const std::vector<int>& items) {
    int sum = 0;
    for_each_item(items, [this, &sum](int item) { sum += item * value_; });
    return sum;
  }

  int sum_under_lock_ok(const std::vector<int>& items) {
    std::lock_guard<std::mutex> lock(mutex_);
    int sum = 0;
    for_each_item(items, [this, &sum](int item) { sum += item * value_; });
    return sum;
  }

  // Known false negative: the stored lambda runs later, possibly on another thread, without the
  // lock, but nothing here calls it.
  void FN_store_callback_bad() {
    callback_ = [this]() { return value_; };
  }

 private:
  template <typename F>
  int with_lock(F f) {
    std::lock_guard<std::mutex> lock(mutex_);
    return f();
  }

  int value_ = 0;
  std::mutex mutex_;
  std::function<int()> callback_;
};

// A write a lambda makes under the lock is a write of the enclosing object.
class LockedWriteInLambda {
 public:
  void set(int v) {
    with_lock([this, v]() { value_ = v; });
  }

  int read_under_lock_ok() {
    std::lock_guard<std::mutex> lock(mutex_);
    return value_;
  }

  // races with the write set() makes through the lambda
  int read_bad() { return value_; }

  // Known false negative: an unprotected write is not reported in C++, in a lambda or not.
  void FN_write_in_lambda_bad(int v) {
    auto put = [this, v]() { value_ = v; };
    put();
  }

 private:
  template <typename F>
  void with_lock(F f) {
    std::lock_guard<std::mutex> lock(mutex_);
    f();
  }

  int value_ = 0;
  std::mutex mutex_;
};

// Only the constructor writes the field, through a public template that takes the lock. In the
// template the lambda's write is not tied to an object yet: it is judged in the constructor.
class WrittenOnlyWhileConstructed {
 public:
  WrittenOnlyWhileConstructed() {
    locked([this]() { value_ = 1; });
  }

  template <typename F>
  void locked(F f) {
    std::lock_guard<std::mutex> lock(mutex_);
    f();
  }

  int read_ok() { return value_; }

 private:
  int value_ = 0;
  std::mutex mutex_;
};

// The object is not shared yet while it is being constructed.
class Constructed {
 public:
  Constructed() {
    auto init = [this]() { copy_ = value_; };
    init();
  }

  void set(int v) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = v;
  }

 private:
  int value_ = 0;
  int copy_ = 0;
  std::mutex mutex_;
};

// [*this] captures a copy of the object, so the lambda reads the copy's fields.
class CopiedObject {
 public:
  void set(int v) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = v;
  }

  int read_copy_ok() {
    auto get = [*this]() { return value_; };
    return get();
  }

 private:
  int value_ = 0;
  static std::mutex mutex_;
};

// A condition variable's predicate runs with the lock held.
class Waiter {
 public:
  void notify() {
    {
      std::lock_guard<std::mutex> lock(mutex_);
      ready_ = true;
    }
    cv_.notify_one();
  }

  void wait_for_ready_ok() {
    std::unique_lock<std::mutex> lock(mutex_);
    wait(lock, [this]() { return ready_; });
  }

  // control: the same read without the lock
  bool is_ready_bad() { return ready_; }

 private:
  template <typename Predicate>
  void wait(std::unique_lock<std::mutex>& lock, Predicate predicate) {
    while (!predicate()) {
      cv_.wait(lock);
    }
  }

  bool ready_ = false;
  std::mutex mutex_;
  std::condition_variable cv_;
};

// The closure a static holds was made by the first call, for another object: reading through it
// does not read this object.
class StaticClosure {
 public:
  int read_static_ok() {
    static StaticClosure local;
    local.once(true);
    return once(false);
  }

  void write() {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = 1;
  }

 private:
  int once(bool init) {
    const auto captured = [this]() { return value_; };
    static const auto stored = captured;
    return init ? 0 : stored();
  }

  int value_ = 0;
  std::mutex mutex_;
};

// The locked caller calls the helper on a fresh object: the lambda's read of this object under the
// lock says nothing about the helper's receiver, so it gives the helper no lock credit, and the
// unlocked call below still races with write().
class HelperOnFreshObject {
 protected:
  template <typename F>
  int read_in_helper_bad(const F& f) {
    return y_ + f();
  }

 public:
  auto make_and_call_locked() {
    HelperOnFreshObject fresh;
    auto read_z = [this]() { return z_; };
    std::lock_guard<std::mutex> lock(mutex_);
    return (void)fresh.read_in_helper_bad(read_z), read_z;
  }

  void write() {
    std::lock_guard<std::mutex> lock(mutex_);
    y_ = 1;
  }

  friend int call_unlocked(HelperOnFreshObject& object) {
    auto read_z = object.make_and_call_locked();
    return object.read_in_helper_bad(read_z);
  }

 private:
  int y_ = 0;
  int z_ = 0;
  std::mutex mutex_;
};

// A closure held by another object: what it captured is reached through the holder, so the
// holder's unlocked call races with its locked one when the holder is shared.
template <typename F>
class Holder {
 public:
  explicit Holder(F f) : f_(f) {}

  void call_bad() { f_(); }

  void call_under_lock_ok() {
    std::lock_guard<std::mutex> lock(mutex_);
    f_();
  }

 private:
  F f_;
  std::mutex mutex_;
};

class HeldClosure {
 public:
  void run_ok() {
    Holder holder([this]() { value_ = value_ + 1; });
    holder.call_bad();
    holder.call_under_lock_ok();
  }

 private:
  int value_ = 0;
};

class Receivers {
  int read() {
    return [this]() { return value_; }();
  }

  auto make_reader() {
    return [this]() { return value_; };
  }

 public:
  int generic_lambda_bad() {
    auto get = [this](auto offset) { return value_ + offset; };
    return get(1);
  }

  int on_fresh_object_ok() {
    Receivers fresh;
    return fresh.read();
  }

  int on_this_object_bad() { return read(); }

  int lock_in_lambda_ok() {
    return [this]() {
      std::lock_guard<std::mutex> lock(mutex_);
      return value_;
    }();
  }

  // Known false negative: the closure a method returns is called here, but which object it
  // captured is known only inside that method.
  int FN_returned_closure_bad() { return make_reader()(); }

  void write() {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = 1;
  }

 private:
  int value_ = 0;
  std::mutex mutex_;
};

// A closure received as a parameter gives the helpers it is passed through the same lock evidence
// as before captured objects were resolved, in both directions.
struct ImmutableSource {
  int x = 1;
  auto callback() const {
    return [this]() { return x; };
  }
};

using Callback = decltype(std::declval<const ImmutableSource&>().callback());

class HelperDeniedCredit {
 protected:
  int read_in_helper_bad(const Callback& f) { return y_ + f(); }

 public:
  void write() {
    std::lock_guard<std::mutex> lock(mutex_);
    y_ = 1;
  }

  int same_receiver_under_lock_ok(const Callback& f) {
    std::lock_guard<std::mutex> lock(mutex_);
    return read_in_helper_bad(f);
  }

  int on_fresh_unlocked_ok(const Callback& f) {
    HelperDeniedCredit local;
    return local.read_in_helper_bad(f);
  }

  friend int read_shared_unlocked(HelperDeniedCredit& object, const Callback& f) {
    return object.read_in_helper_bad(f);
  }

 private:
  int y_ = 0;
  std::mutex mutex_;
};

class HelperGrantedCredit final {
 protected:
  int read_in_helper_ok(const Callback& f) { return y_ + f(); }

 public:
  void write() {
    std::lock_guard<std::mutex> lock(mutex_);
    y_ = 1;
  }

  int on_fresh_under_lock_ok(const Callback& f) {
    HelperGrantedCredit local;
    std::lock_guard<std::mutex> lock(mutex_);
    return local.read_in_helper_ok(f);
  }

  friend int read_shared_under_lock(HelperGrantedCredit& object, const Callback& f) {
    std::lock_guard<std::mutex> lock(object.mutex_);
    return object.read_in_helper_ok(f);
  }

 private:
  int y_ = 0;
  std::mutex mutex_;
};

// The closure in a local is replaced by one made for another object before it is called.
class ReplacedClosure {
 public:
  auto read_replaced_ok(bool read) {
    auto f = [this]() { return value_; };
    if (!read) {
      return f;
    }
    static ReplacedClosure never_written;
    using F = decltype(f);
    f.~F();
    new (&f) F(never_written.read_replaced_ok(false));
    (void)f();
    return f;
  }

  // Known false negative: the closure is replaced on one path only, so which object it holds is
  // not known after the paths join, although on the other path it still reads this object.
  auto FN_maybe_replaced_bad(bool read, bool replace) {
    auto f = [this]() { return value_; };
    if (!read) {
      return f;
    }
    if (replace) {
      static ReplacedClosure never_written;
      using F = decltype(f);
      f.~F();
      new (&f) F(never_written.FN_maybe_replaced_bad(false, false));
    }
    (void)f();
    return f;
  }

  void write() {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = 1;
  }

 private:
  int value_ = 0;
  std::mutex mutex_;
};

// A helper that destroys the closure it is given and makes it again from the closure the same
// lambda made for another object reads that object when it calls it; one that calls the closure as
// it was given reads this one.
class ReplacedInHelper {
 public:
  auto read_replaced_by_reference_ok(ReplacedInHelper* other) {
    auto f = [this]() { return value_; };
    if (other == nullptr) {
      return f;
    }
    auto replacement = other->read_replaced_by_reference_ok(nullptr);
    replace_by_reference_then_call(f, replacement);
    return f;
  }

  auto read_replaced_by_value_ok(ReplacedInHelper* other) {
    auto f = [this]() { return value_; };
    if (other == nullptr) {
      return f;
    }
    auto replacement = other->read_replaced_by_value_ok(nullptr);
    replace_by_value_then_call(f, replacement);
    return f;
  }

  auto read_replaced_through_pointer_ok(ReplacedInHelper* other) {
    auto f = [this]() { return value_; };
    if (other == nullptr) {
      return f;
    }
    auto replacement = other->read_replaced_through_pointer_ok(nullptr);
    replace_through_pointer_then_call(f, replacement);
    return f;
  }

  // the helper replaces the closure through one parameter and calls it through the other
  auto read_replaced_through_alias_ok(ReplacedInHelper* other) {
    auto f = [this]() { return value_; };
    if (other == nullptr) {
      return f;
    }
    auto replacement = other->read_replaced_through_alias_ok(nullptr);
    replace_second_then_call_first(f, f, replacement);
    return f;
  }

  int read_by_reference_bad() {
    auto f = [this]() { return value_; };
    return call_by_reference(f);
  }

  int read_by_value_bad() {
    auto f = [this]() { return value_; };
    return call_by_value(f);
  }

  int read_forwarded_bad() {
    auto f = [this]() { return value_; };
    return forward_by_reference(f);
  }

  // the closure is replaced only after the helper has called it
  auto read_before_replaced_bad(ReplacedInHelper* other) {
    auto f = [this]() { return value_; };
    if (other == nullptr) {
      return f;
    }
    auto replacement = other->read_before_replaced_bad(nullptr);
    call_then_replace(f, replacement);
    return f;
  }

  void write() {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = 1;
  }

 private:
  template <typename F>
  static void replace_by_reference_then_call(F& f, const F& replacement) {
    f.~F();
    new (&f) F(replacement);
    (void)f();
  }

  template <typename F>
  static void replace_by_value_then_call(F f, const F& replacement) {
    f.~F();
    new (&f) F(replacement);
    (void)f();
  }

  template <typename F>
  static void replace_through_pointer_then_call(F& f, const F& replacement) {
    F* pointer = &f;
    pointer->~F();
    new (pointer) F(replacement);
    (void)f();
  }

  template <typename F>
  static void replace_second_then_call_first(F& first, F& second, const F& replacement) {
    second.~F();
    new (&second) F(replacement);
    (void)first();
  }

  template <typename F>
  static int call_by_reference(F& f) {
    return f();
  }

  template <typename F>
  static int call_by_value(F f) {
    return f();
  }

  template <typename F>
  static int forward_by_reference(F& f) {
    return call_by_reference(f);
  }

  template <typename F>
  static void call_then_replace(F& f, const F& replacement) {
    (void)f();
    f.~F();
    new (&f) F(replacement);
  }

  int value_ = 0;
  std::mutex mutex_;
};

template <typename F>
int copy_then_call(F original) {
  auto local = original;
  return local();
}

template <typename F>
struct Cell {
  F f;
  int invoke() const { return f(); }
};

class Copies {
 public:
  void write() {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = 1;
    values_[0] = 1;
  }

  int copies_bad() {
    auto a = [this]() { return value_; };
    auto b = a;
    auto c = b;
    return c();
  }

  int array_element_bad() {
    return [this]() { return values_[0]; }();
  }

  // Known false negatives: which object the closure captured is followed through copies between
  // locals only, not through a reference, a parameter, a member or a choice between closures.
  int FN_reference_alias_bad() {
    auto a = [this]() { return value_; };
    const auto& b = a;
    return b();
  }

  int FN_copied_parameter_bad() {
    return copy_then_call([this]() { return value_; });
  }

  int FN_member_bad() {
    auto f = [this]() { return value_; };
    Cell<decltype(f)> cell{f};
    return cell.invoke();
  }

  int FN_conditional_bad(bool copy) {
    auto first = [this]() { return value_; };
    auto second = first;
    auto choice = copy ? first : second;
    return choice();
  }

 private:
  int value_ = 0;
  int values_[2] = {0, 0};
  std::mutex mutex_;
};

} // namespace lambda_captured_this
