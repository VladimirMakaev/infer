/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>

class Noreturn {
 public:
  Noreturn() {}

  int get_x_without_lock() { return x; }

  void write_not_under_lock() {
    { std::unique_lock<std::mutex> g(mutex_); }
    x = 0;
  }

  [[noreturn]] void never_returns();

  void indirectly_never_returns() { never_returns(); }

  void may_not_return(bool b) {
    if (b)
      never_returns();
  }

  void never_returns_under_lock() {
    std::unique_lock<std::mutex> g(mutex_);
    never_returns();
  }

  void write_after_never_returns_under_lock() {
    never_returns_under_lock();
    x = 0;
  }

  void write_after_indirect_never_returns_under_lock() {
    std::unique_lock<std::mutex> g(mutex_);
    indirectly_never_returns();
    x = 0;
  }

  int get_y_without_lock() { return y; }

  void write_after_call_to_may_never_return_under_lock_bad(bool b) {
    std::unique_lock<std::mutex> g(mutex_);
    may_not_return(b);
    y = 0;
  }

 private:
  int x;
  int y;
  std::mutex mutex_;
};

// Code after a call to a function that is found never to return is dead,
// including in a helper that returns on another branch, so a write there must
// not race with anything, even when the helper is called with a lock held.
class DeadWriteInHelper {
 public:
  [[noreturn]] void fail();
  void indirectly_fails() { fail(); }

  void set_unless_bad(bool bad, int v) {
    if (bad) {
      indirectly_fails();
      value_ = v;
    }
  }

  void set_locked(bool bad, int v) {
    std::lock_guard<std::mutex> guard(mutex_);
    set_unless_bad(bad, v);
  }

  int get_ok() { return value_; }

 private:
  int value_;
  std::mutex mutex_;
};

class DeadCallInHelper {
 public:
  [[noreturn]] void fail();
  void indirectly_fails() { fail(); }
  void store(int v) { value_ = v; }

  void store_unless_bad(bool bad, int v) {
    if (bad) {
      indirectly_fails();
      store(v);
    }
  }

  void store_locked(bool bad, int v) {
    std::lock_guard<std::mutex> guard(mutex_);
    store_unless_bad(bad, v);
  }

  int get_ok() { return value_; }

 private:
  int value_;
  std::mutex mutex_;
};

// control: the same helper with the write reachable
class LiveWriteInHelper {
 public:
  void set_if(bool cond, int v) {
    if (cond) {
      value_ = v;
    }
  }

  void set_locked(bool cond, int v) {
    std::lock_guard<std::mutex> guard(mutex_);
    set_if(cond, v);
  }

  int get_bad() { return value_; }

 private:
  int value_;
  std::mutex mutex_;
};

// the read races with the live write, which is the one to name
class DeadAndLiveWrites {
 public:
  [[noreturn]] void fail();
  void indirectly_fails() { fail(); }

  void set_unless_bad(bool bad, int v) {
    if (bad) {
      indirectly_fails();
      value_ = v;
    }
  }

  void set_locked(bool bad, int v) {
    std::lock_guard<std::mutex> guard(mutex_);
    set_unless_bad(bad, v);
  }

  void reset_locked() {
    std::lock_guard<std::mutex> guard(mutex_);
    value_ = 0;
  }

  int get_bad() { return value_; }

 private:
  int value_;
  std::mutex mutex_;
};

// A virtual call may reach an override that returns, so the write after it is
// reachable even though this version of the method never returns.
class VirtualHook {
 public:
  [[noreturn]] void fail();
  virtual void hook() { fail(); }

  void set_after_hook(bool run, int v) {
    if (run) {
      hook();
      value_ = v;
    }
  }

  void set_locked(bool run, int v) {
    std::lock_guard<std::mutex> guard(mutex_);
    set_after_hook(run, v);
  }

  int get_bad() { return value_; }

 private:
  int value_;
  std::mutex mutex_;
};

class ReturningHook : public VirtualHook {
 public:
  void hook() override {}
};

// control: a final method has no override, so the write after it is dead
class FinalHook {
 public:
  [[noreturn]] void fail();
  virtual void hook() final { fail(); }

  void set_after_hook(bool run, int v) {
    if (run) {
      hook();
      value_ = v;
    }
  }

  void set_locked(bool run, int v) {
    std::lock_guard<std::mutex> guard(mutex_);
    set_after_hook(run, v);
  }

  int get_ok() { return value_; }

 private:
  int value_;
  std::mutex mutex_;
};

// A function whose only call may return may return too, so the write after it
// is reachable.
class WrappedVirtualHook {
 public:
  [[noreturn]] void fail();
  virtual void hook() { fail(); }
  void run_hook() { hook(); }

  void set_after_hook(bool run, int v) {
    if (run) {
      run_hook();
      value_ = v;
    }
  }

  void set_locked(bool run, int v) {
    std::lock_guard<std::mutex> guard(mutex_);
    set_after_hook(run, v);
  }

  int get_bad() { return value_; }

 private:
  int value_;
  std::mutex mutex_;
};

class StoppingHook {
 public:
  [[noreturn]] void fail();
  virtual void hook() { fail(); }
};

// control: a local object's dynamic type is its static type, so the virtual
// call runs the method that never returns and the write after it is dead
class LocalObjectHook {
 public:
  void set_after_hook(bool run, int v) {
    if (run) {
      StoppingHook stopper;
      stopper.hook();
      value_ = v;
    }
  }

  void set_locked(bool run, int v) {
    std::lock_guard<std::mutex> guard(mutex_);
    set_after_hook(run, v);
  }

  int get_ok() { return value_; }

 private:
  int value_;
  std::mutex mutex_;
};

// control: likewise for [this] in a final class, whatever class declares the
// method
class InheritedHookInFinalClass final : public StoppingHook {
 public:
  void set_after_hook(bool run, int v) {
    if (run) {
      hook();
      value_ = v;
    }
  }

  void set_locked(bool run, int v) {
    std::lock_guard<std::mutex> guard(mutex_);
    set_after_hook(run, v);
  }

  int get_ok() { return value_; }

 private:
  int value_;
  std::mutex mutex_;
};

// control: nor does a method of a final class
class HookInFinalClass final {
 public:
  [[noreturn]] void fail();
  virtual void hook() { fail(); }

  void set_after_hook(bool run, int v) {
    if (run) {
      hook();
      value_ = v;
    }
  }

  void set_locked(bool run, int v) {
    std::lock_guard<std::mutex> guard(mutex_);
    set_after_hook(run, v);
  }

  int get_ok() { return value_; }

 private:
  int value_;
  std::mutex mutex_;
};

// control: a member object's dynamic type is its static type too
class MemberObjectHook {
 public:
  void set_after_hook(bool run, int v) {
    if (run) {
      stopper_.hook();
      value_ = v;
    }
  }

  void set_locked(bool run, int v) {
    std::lock_guard<std::mutex> guard(mutex_);
    set_after_hook(run, v);
  }

  int get_ok() { return value_; }

 private:
  StoppingHook stopper_;
  int value_;
  std::mutex mutex_;
};

// control: code after a call that never returns stays dead, whatever it calls
class DeadCodeCalls {
 public:
  [[noreturn]] void fail();
  void indirectly_fails() { fail(); }
  void note() {}
  virtual void hook() { fail(); }

  void set_after_calls(bool bad, int v) {
    if (bad) {
      indirectly_fails();
      note();
      hook();
      value_ = v;
    }
  }

  void set_locked(bool bad, int v) {
    std::lock_guard<std::mutex> guard(mutex_);
    set_after_calls(bad, v);
  }

  int get_ok() { return value_; }

 private:
  int value_;
  std::mutex mutex_;
};
