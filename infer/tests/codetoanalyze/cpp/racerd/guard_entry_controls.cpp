/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Header-free controls for guard-formal entry requirements and caller-credit boundaries.
namespace std {
struct __attribute__((capability("mutex"))) mutex { void lock(); void unlock(); };
template<class M> struct unique_lock {
  unique_lock();
  explicit unique_lock(M&);
  unique_lock(unique_lock&&);
  ~unique_lock();
  void unlock();
};
template<class T> T&& move(T& value) { return static_cast<T&&>(value); }
template<class M> struct lock_guard {
  explicit lock_guard(M&);
  ~lock_guard();
};
}

// c1: an open public API remains a reporting entry point.
class OpenCounter {
  std::mutex mutex_;
  int value_ = 0;
 public:
  void write_ok(int value) { std::lock_guard<std::mutex> l(mutex_); value_ = value; }
  int read_bad() { return value_; }
  int read_locked_ok() { std::lock_guard<std::mutex> l(mutex_); return read_bad(); }
};

// c2/c4: protected helpers and chains with only locked callers remain silent.
class LockedHelpers {
  std::mutex mutex_;
  int value_ = 0;
 protected:
  int leaf_ok() { return value_; }
  int middle_ok() { return leaf_ok(); }
 public:
  void write_ok(int value) { std::lock_guard<std::mutex> l(mutex_); value_ = value; }
  int direct_ok() { std::lock_guard<std::mutex> l(mutex_); return leaf_ok(); }
  int chain_ok() { std::lock_guard<std::mutex> l(mutex_); return middle_ok(); }
};

// c3/c5: one unlocked caller denies helper credit, even with other locked callers.
class MixedHelpers {
  std::mutex mutex_;
  int value_ = 0;
 protected:
  int leaf_bad() { return value_; }
  int middle_bad() { return leaf_bad(); }
 public:
  void write_ok(int value) { std::lock_guard<std::mutex> l(mutex_); value_ = value; }
  int locked_ok() { std::lock_guard<std::mutex> l(mutex_); return middle_bad(); }
  int unlocked_bad() { return middle_bad(); }
};

namespace {
// c6: anonymous namespace membership alone earns no caller credit.
class LocalCounter {
  std::mutex mutex_;
  int value_ = 0;
 public:
  void write_ok(int value) { std::lock_guard<std::mutex> l(mutex_); value_ = value; }
  int read_ok() { return value_; }
  int call_locked_ok() { std::lock_guard<std::mutex> l(mutex_); return read_ok(); }
};
}

// c7: a guard reference is an entry requirement only when the body touches no lock.
class GuardFormalCounter {
  std::mutex mutex_;
  int value_ = 0;
 public:
  void write_ok(int value) { std::lock_guard<std::mutex> l(mutex_); value_ = value; }
  int read_ok(std::unique_lock<std::mutex>& guard) { return value_; }
  int call_locked_ok() { std::unique_lock<std::mutex> guard(mutex_); return read_ok(guard); }
  int read_value_ok(std::unique_lock<std::mutex> guard) { return value_; }
  int value_call_locked_ok() {
    std::unique_lock<std::mutex> guard(mutex_);
    return read_value_ok(std::move(guard));
  }
  int default_guard_caller_bad() {
    std::unique_lock<std::mutex> guard;
    return read_ok(guard);
  }
  // A pointer is not the approved reference/value carrier.
  int pointer_read_bad(std::unique_lock<std::mutex>* guard) { return value_; }
  int pointer_call_locked_ok() {
    std::unique_lock<std::mutex> guard(mutex_);
    return pointer_read_bad(&guard);
  }
};

// c8: adding an entry requirement after an unlock would hide this real race.
class UnlockingGuardCounter {
  std::mutex mutex_;
  int value_ = 0;
 public:
  void write_ok(int value) { std::lock_guard<std::mutex> l(mutex_); value_ = value; }
  int unlock_then_read_bad(std::unique_lock<std::mutex>& guard) {
    guard.unlock();
    return value_;
  }
  int caller_bad() {
    std::unique_lock<std::mutex> guard(mutex_);
    return unlock_then_read_bad(guard);
  }
};

struct __attribute__((scoped_lockable)) AnnotatedGuard {};
class ScopedGuardCounter {
  std::mutex mutex_;
  int value_ = 0;
 public:
  void write_ok(int value) { std::lock_guard<std::mutex> l(mutex_); value_ = value; }
  int read_ok(AnnotatedGuard& guard) { return value_; }
  int caller_ok() {
    std::lock_guard<std::mutex> held(mutex_);
    AnnotatedGuard guard;
    return read_ok(guard);
  }
  int required_read_ok() __attribute__((requires_capability(mutex_))) { return value_; }
  int requires_caller_ok() {
    std::lock_guard<std::mutex> held(mutex_);
    return required_read_ok();
  }
  int required_unlock_bad() __attribute__((requires_capability(mutex_))) {
    mutex_.unlock();
    return value_;
  }
  int requires_unlock_caller_bad() {
    std::unique_lock<std::mutex> held(mutex_);
    return required_unlock_bad();
  }
};

// c9: private nesting is a separate carrier; guard-formal entry credit does not fix it.
class PrivateNestedCounter {
  struct State {
    std::mutex mutex;
    int value = 0;
    void write_ok(int v) { std::lock_guard<std::mutex> l(mutex); value = v; }
    int FP_read_only_locked_ok() { return value; }
    int locked_ok() { std::lock_guard<std::mutex> l(mutex); return FP_read_only_locked_ok(); }
  } state_;
 public:
  void write_ok(int value) { state_.write_ok(value); }
  int read_ok() { return state_.locked_ok(); }
};

// c10: removing entry points instead of earning credit would lose the unlocked caller.
class PrivateNestedWithUnlockedCaller {
  struct State {
    std::mutex mutex;
    int value = 0;
    void write_ok(int v) { std::lock_guard<std::mutex> l(mutex); value = v; }
    int read_bad() { return value; }
    int locked_ok() { std::lock_guard<std::mutex> l(mutex); return read_bad(); }
  } state_;
 public:
  void write_ok(int value) { state_.write_ok(value); }
  int locked_ok() { return state_.locked_ok(); }
  int unlocked_bad() { return state_.read_bad(); }
};

// c11: a publicly nested type remains an open API.
struct PublicNestedCounter {
  struct State {
    std::mutex mutex;
    int value = 0;
    void write_ok(int v) { std::lock_guard<std::mutex> l(mutex); value = v; }
    int read_bad() { return value; }
    int locked_ok() { std::lock_guard<std::mutex> l(mutex); return read_bad(); }
  };
};

struct CounterInterface { virtual int read() = 0; };
namespace {
// c12: a closed type can still escape through a public virtual interface.
class LocalVirtualCounter : public CounterInterface {
  std::mutex mutex_;
  int value_ = 0;
 public:
  void write_ok(int value) { std::lock_guard<std::mutex> l(mutex_); value_ = value; }
  int read() override { return value_; }
  int known_locked_caller_ok() { std::lock_guard<std::mutex> l(mutex_); return read(); }
};
}
int virtual_dispatch_bad(CounterInterface& counter) { return counter.read(); }

int use_local_counter_ok() {
  static LocalCounter counter;
  counter.write_ok(1);
  return counter.call_locked_ok();
}
int use_local_virtual_counter_bad() {
  static LocalVirtualCounter counter;
  counter.write_ok(1);
  (void)counter.known_locked_caller_ok();
  return virtual_dispatch_bad(counter);
}

// A legal namespace may resemble the exporter prefix; it is not anonymous.
namespace anonymous_namespace_ordinary {
class OpenCounter {
  std::mutex mutex_;
  int value_ = 0;
 public:
  void write_ok(int value) { std::lock_guard<std::mutex> l(mutex_); value_ = value; }
  int read_bad() { return value_; }
  int call_locked_ok() { std::lock_guard<std::mutex> l(mutex_); return read_bad(); }
};
}

namespace {
// c10 companion: even a closed type must keep its unlocked public caller.
class LocalMixedCounter {
  std::mutex mutex_;
  int value_ = 0;
 public:
  void write_ok(int value) { std::lock_guard<std::mutex> l(mutex_); value_ = value; }
  int read_bad() { return value_; }
  int call_locked_ok() { std::lock_guard<std::mutex> l(mutex_); return read_bad(); }
  int call_unlocked_bad() { return read_bad(); }
};
}
int use_local_mixed_counter_bad() {
  static LocalMixedCounter counter;
  counter.write_ok(1);
  (void)counter.call_locked_ok();
  return counter.call_unlocked_bad();
}

namespace std {
struct thread {
  thread(...);
  void join();
};
}

namespace {
// A nonvirtual method's address can escape even with only locked direct callers.
class LocalEscapingCounter {
  std::mutex mutex_;
  int value_ = 0;
 public:
  void write_ok(int value) { std::lock_guard<std::mutex> l(mutex_); value_ = value; }
  int read_unlocked_bad() { return value_; }
  int known_locked_caller_ok() {
    std::lock_guard<std::mutex> l(mutex_);
    return read_unlocked_bad();
  }
  void start_worker() {
    std::thread worker(&LocalEscapingCounter::read_unlocked_bad, this);
    worker.join();
  }
};

// Taking an address does not invalidate the lock acquired inside the pointed-to body.
class LocalLockedAddressCounter {
  std::mutex mutex_;
  int value_ = 0;
 public:
  void write_ok(int value) { std::lock_guard<std::mutex> l(mutex_); value_ = value; }
  int read_locked_ok() { std::lock_guard<std::mutex> l(mutex_); return value_; }
  void start_worker() {
    std::thread worker(&LocalLockedAddressCounter::read_locked_ok, this);
    worker.join();
  }
};
}

void use_local_escaping_counter() {
  static LocalEscapingCounter counter;
  counter.write_ok(1);
  (void)counter.known_locked_caller_ok();
  counter.start_worker();
}

void use_local_locked_address_counter() {
  static LocalLockedAddressCounter counter;
  counter.write_ok(1);
  counter.start_worker();
}

namespace {
// A stored member pointer is an escape even when the only direct caller holds a lock.
class LocalTableCounter {
  std::mutex mutex_;
  int value_ = 0;
 public:
  void write_ok(int value) { std::lock_guard<std::mutex> l(mutex_); value_ = value; }
  int read_unlocked_bad() { return value_; }
  int known_locked_caller_ok() {
    std::lock_guard<std::mutex> l(mutex_);
    return read_unlocked_bad();
  }
  void start_worker() {
    int (LocalTableCounter::*table[])() = {&LocalTableCounter::read_unlocked_bad};
    std::thread worker(table[0], this);
    worker.join();
  }
};

// The pointer constant is stored before the lambda captures it.
class LocalLambdaCounter {
  std::mutex mutex_;
  int value_ = 0;
 public:
  void write_ok(int value) { std::lock_guard<std::mutex> l(mutex_); value_ = value; }
  int read_unlocked_bad() { return value_; }
  int known_locked_caller_ok() {
    std::lock_guard<std::mutex> l(mutex_);
    return read_unlocked_bad();
  }
  void start_worker() {
    int (LocalLambdaCounter::*member)() = &LocalLambdaCounter::read_unlocked_bad;
    auto callback = [member] { return member; };
    std::thread worker(callback(), this);
    worker.join();
  }
};
}

void use_local_table_counter() {
  static LocalTableCounter counter;
  counter.write_ok(1);
  (void)counter.known_locked_caller_ok();
  counter.start_worker();
}
void use_local_lambda_counter() {
  static LocalLambdaCounter counter;
  counter.write_ok(1);
  (void)counter.known_locked_caller_ok();
  counter.start_worker();
}
