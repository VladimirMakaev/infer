/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <chrono>
#include <mutex>
#include <thread>

// A protected helper is credited with its callers' lock when every caller in the class holds it:
// its unprotected accesses are then dropped. These shapes pin what decides that credit around an
// owns_lock() test, which RacerD counts as one more acquisition, and around callers that are not
// methods of the class. In each class the writer holds the mutex that the readers need.
namespace owns_lock_credit {

[[noreturn]] void die();

inline void wait_like(std::unique_lock<std::mutex>& lock) {
  if (!lock.owns_lock()) {
    die();
  }
}

// poll() waits in a scope and calls the helper after the guard is gone, so the helper races with
// set(). The owns_lock() test in wait_like() still counts as held after the scope, so the race is
// missed.
class MethodAfterWaitScope {
 public:
  bool poll() {
    {
      std::unique_lock<std::mutex> lock(mutex_);
      wait_like(lock);
    }
    return FN_read_after_wait_scope_bad();
  }

  bool read_locked_ok() {
    std::lock_guard<std::mutex> lock(mutex_);
    return FN_read_after_wait_scope_bad();
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool FN_read_after_wait_scope_bad() { return ready_; }

 private:
  std::mutex mutex_;
  bool ready_ = false;
};

// The same after a thread lambda's waited scope, next to a method that holds the lock. Lambdas do
// not take part in the credit, so the method's lock credits the helper and the race is missed.
class ThreadAfterWaitScopeWithMethod {
 public:
  void start() {
    thread_ = std::thread([this]() {
      {
        std::unique_lock<std::mutex> lock(mutex_);
        wait_like(lock);
      }
      sink(FN_read_after_wait_scope_bad());
    });
  }

  bool read_locked_ok() {
    std::lock_guard<std::mutex> lock(mutex_);
    return FN_read_after_wait_scope_bad();
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 protected:
  bool FN_read_after_wait_scope_bad() { return ready_; }

 private:
  static void sink(bool);
  std::mutex mutex_;
  bool ready_ = false;
  std::thread thread_;
};

// middle() is only called with the data mutex held and touches no lock but its own guard, which it
// releases itself, so the helper always runs under the data mutex. middle() touching a lock stops
// the credit from passing through it.
class OwnGuardOnly final {
 public:
  int read_ok() {
    std::lock_guard<std::mutex> lock(data_mu_);
    return middle();
  }

  void write(int value) {
    std::lock_guard<std::mutex> lock(data_mu_);
    value_ = value;
  }

 protected:
  int middle() {
    { std::unique_lock<std::mutex> scoped(aux_mu_); }
    return FP_helper_ok();
  }
  int FP_helper_ok() { return value_; }

 private:
  std::mutex data_mu_;
  std::mutex aux_mu_;
  int value_ = 0;
};

// middle() touches no lock at all, so its caller's lock passes through it.
class NoLockInMiddle final {
 public:
  int read_ok() {
    std::lock_guard<std::mutex> lock(data_mu_);
    return middle();
  }

  void write(int value) {
    std::lock_guard<std::mutex> lock(data_mu_);
    value_ = value;
  }

 protected:
  int middle() { return helper_ok(); }
  int helper_ok() { return value_; }

 private:
  std::mutex data_mu_;
  int value_ = 0;
};

// middle() tests its own guard and calls the helper after the scope; its only caller takes no lock,
// so the helper races with write(). The owns_lock() test makes the call look locked.
class TestedGuardUnlockedCaller final {
 public:
  int read_unlocked() { return middle(); }

  void write(int value) {
    std::lock_guard<std::mutex> lock(data_mu_);
    value_ = value;
  }

 protected:
  int middle() {
    {
      std::unique_lock<std::mutex> scoped(aux_mu_);
      if (!scoped.owns_lock())
        return 0;
    }
    return FN_helper_bad();
  }
  int FN_helper_bad() { return value_; }

 private:
  std::mutex data_mu_;
  std::mutex aux_mu_;
  int value_ = 0;
};

// Two thread lambdas call the helper: one holds the lock, one does not.
class LockedAndUnlockedLambdas {
 public:
  void start() {
    t1_ = std::thread([this]() {
      std::lock_guard<std::mutex> lock(mutex_);
      sink(read_helper_bad());
    });
    t2_ = std::thread([this]() { sink(read_helper_bad()); });
  }

  void set(bool ready) {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = ready;
  }

 protected:
  bool read_helper_bad() { return ready_; }

 private:
  static void sink(bool);
  bool ready_ = false;
  std::mutex mutex_;
  std::thread t1_;
  std::thread t2_;
};

// One thread lambda calls the helper under the lock and again after releasing it.
class OneLambdaBothSites {
 public:
  void start() {
    t_ = std::thread([this]() {
      {
        std::lock_guard<std::mutex> lock(mutex_);
        sink(read_helper_bad());
      }
      sink(read_helper_bad());
    });
  }

  void set(bool ready) {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = ready;
  }

 protected:
  bool read_helper_bad() { return ready_; }

 private:
  static void sink(bool);
  bool ready_ = false;
  std::mutex mutex_;
  std::thread t_;
};

// A thread lambda calls the helper after a waited guard's scope, and a second one holds the lock.
class AfterWaitScopePlusLockedLambda {
 public:
  void start() {
    t1_ = std::thread([this]() {
      {
        std::unique_lock<std::mutex> lock(mutex_);
        wait_like(lock);
      }
      sink(read_after_wait_scope_bad());
    });
    t2_ = std::thread([this]() {
      std::lock_guard<std::mutex> lock(mutex_);
      sink(read_after_wait_scope_bad());
    });
  }

  void set(bool ready) {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = ready;
  }

 protected:
  bool read_after_wait_scope_bad() { return ready_; }

 private:
  static void sink(bool);
  bool ready_ = false;
  std::mutex mutex_;
  std::thread t1_;
  std::thread t2_;
};

// The caller requires the data mutex, and tests a guard on another mutex before calling the helper:
// the data mutex is held at the call.
class RequiresCaller {
 public:
  int read_requires_ok() __attribute__((requires_capability(data_mu_))) {
    {
      std::unique_lock<std::mutex> scoped(aux_mu_);
      if (!scoped.owns_lock())
        return 0;
    }
    return helper_ok();
  }

  void write(int value) {
    std::lock_guard<std::mutex> lock(data_mu_);
    value_ = value;
  }

 protected:
  int helper_ok() { return value_; }

 private:
  std::mutex data_mu_;
  std::mutex aux_mu_;
  int value_ = 0;
};

// A timed guard is not counted when it is built; the owns_lock() test is the only record that its
// mutex is held at the call.
class TimedGuardTested {
 public:
  int read_ok() {
    std::unique_lock<std::timed_mutex> timed(mu_, std::chrono::milliseconds(10));
    if (!timed.owns_lock())
      return 0;
    return helper_ok();
  }

  void write(int value) {
    std::lock_guard<std::timed_mutex> lock(mu_);
    value_ = value;
  }

 protected:
  int helper_ok() { return value_; }

 private:
  std::timed_mutex mu_;
  int value_ = 0;
};

// middle() adopts its caller's lock in a guard and unlocks it, so the helper runs without the lock.
class AdoptRelease {
 public:
  int read() {
    std::lock_guard<std::mutex> lock(data_mu_);
    return middle();
  }

  void write(int value) {
    std::lock_guard<std::mutex> lock(data_mu_);
    value_ = value;
  }

 protected:
  int middle() {
    std::unique_lock<std::mutex> adopted(data_mu_, std::adopt_lock);
    adopted.unlock();
    int x = helper_bad();
    adopted.lock();
    adopted.release();
    return x;
  }
  int helper_bad() { return value_; }

 private:
  std::mutex data_mu_;
  int value_ = 0;
};

struct Header {
  int size;
};

// The derived class's private initialize() is called only by its constructor, before any other
// thread can see the object.
class Storage {
 public:
  int read() {
    std::lock_guard<std::mutex> lock(mutex_);
    return header_ok() ? header_ok()->size : 0;
  }

  void open(int n) {
    std::lock_guard<std::mutex> lock(mutex_);
    header_ = new Header{n};
  }

  virtual ~Storage() = default;

 protected:
  Header* header_ok() { return header_; }

  std::mutex mutex_;
  Header* header_ = nullptr;
};

class SparseStorage : public Storage {
 public:
  explicit SparseStorage(int n) { initialize(n); }

 private:
  void initialize(int n) {
    if (header_ok() == nullptr) {
      size_ = n;
    }
  }

  int size_ = 0;
};

// A public method of a derived class reads through the helper without the lock.
class RacyStorage {
 public:
  int read() {
    std::lock_guard<std::mutex> lock(mutex_);
    return header_bad() ? header_bad()->size : 0;
  }

  void open(int n) {
    std::lock_guard<std::mutex> lock(mutex_);
    header_ = new Header{n};
  }

  virtual ~RacyStorage() = default;

 protected:
  Header* header_bad() { return header_; }

  std::mutex mutex_;
  Header* header_ = nullptr;
};

class RacyDerived : public RacyStorage {
 public:
  bool peek_unlocked() { return header_bad() != nullptr; }
};

// A public nested struct's public method calls the helper without the lock. Any code holding the
// object can call it, so the helper races with post().
class PublicNested {
 public:
  struct Data {
    void push(int x) { owner->push_bad(x); }
    PublicNested* owner;
  };

  void post(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    push_bad(x);
  }

 protected:
  virtual void push_bad(int x) {
    last_ = x_;
    x_ = x;
  }

  Data data_;

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// Known false positive: the same forwarder in a private nested struct, which only the class can
// name and which it never calls. The type environment does not record that the nested type is
// private, so its public method counts as an entry point.
class PrivateNested {
 public:
  void post(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    FP_push_ok(x);
  }

 protected:
  virtual void FP_push_ok(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  struct Data {
    void push(int x) { owner->FP_push_ok(x); }
    PrivateNested* owner;
  };

  Data data_;
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

} // namespace owns_lock_credit
