/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <atomic>
#include <mutex>
#include <vector>

// clang thread safety annotations, see
// https://clang.llvm.org/docs/ThreadSafetyAnalysis.html
#define GUARDED_BY(x) __attribute__((guarded_by(x)))
#define REQUIRES(...) __attribute__((requires_capability(__VA_ARGS__)))
#define REQUIRES_SHARED(...) \
  __attribute__((requires_shared_capability(__VA_ARGS__)))
#define EXCLUSIVE_LOCKS_REQUIRED(...) \
  __attribute__((exclusive_locks_required(__VA_ARGS__)))
#define ACQUIRE(...) __attribute__((acquire_capability(__VA_ARGS__)))
#define RELEASE(...) __attribute__((release_capability(__VA_ARGS__)))
#define TRY_ACQUIRE(...) __attribute__((try_acquire_capability(__VA_ARGS__)))
#define ASSERT_CAPABILITY(x) __attribute__((assert_capability(x)))
#define SCOPED_CAPABILITY __attribute__((scoped_lockable))
#define NO_THREAD_SAFETY_ANALYSIS __attribute__((no_thread_safety_analysis))

namespace thread_safety_annotations {

// negative requirements `REQUIRES(!mu)` need `operator!`
class __attribute__((capability("mutex"))) Mutex : public std::mutex {
 public:
  const Mutex& operator!() const { return *this; }
  void AssertHeld() const ASSERT_CAPABILITY(this);
};

class Registry {
 public:
  void add(int v) {
    std::lock_guard<std::mutex> lock(mu_);
    add_locked_ok(v);
  }

  int total() {
    std::lock_guard<std::mutex> lock(mu_);
    return total_locked_ok();
  }

  void set_ok(int v) {
    std::lock_guard<std::mutex> lock(mu_);
    total_ = v;
  }

  void add_locked_ok(int v) REQUIRES(mu_) { total_ += v; }

  int total_locked_ok() REQUIRES(mu_) { return total_; }

  int total_locked_shared_ok() REQUIRES_SHARED(mu_) { return total_; }

  int total_locked_old_spelling_ok() EXCLUSIVE_LOCKS_REQUIRED(mu_) {
    return total_;
  }

  int total_locked_out_of_line_ok() REQUIRES(mu_);

  int total_locked_not_other_ok() REQUIRES(mu_, !other_mu_) { return total_; }

  void reset_locked_ok() REQUIRES(mu_) { total_ = 0; }

  int total_unlocked_bad() { return total_; }

  int total_not_locked_bad() REQUIRES(!mu_) { return total_; }

  int total_not_locked_two_attributes_bad() REQUIRES(!mu_)
      REQUIRES(!other_mu_) {
    return total_;
  }

  int total_unlock_in_between_bad() REQUIRES(mu_) {
    mu_.unlock();
    int t = total_;
    mu_.lock();
    return t;
  }

  int total_unlock_in_between_redeclared_bad() REQUIRES(mu_);

  int total_unlock_other_in_between_ok() REQUIRES(mu_, other_mu_) {
    other_mu_.unlock();
    int t = total_;
    other_mu_.lock();
    return t;
  }

  // RacerD does not model assert_capability
  int FP_total_assert_held_ok() {
    mu_.AssertHeld();
    return total_;
  }

  // unlike clang, RacerD keeps checking a method with no_thread_safety_analysis
  // that accesses a guarded_by field: these accesses race with the locked ones
  void reset_no_analysis_bad() NO_THREAD_SAFETY_ANALYSIS { total_ = 0; }

  int total_no_analysis_bad() NO_THREAD_SAFETY_ANALYSIS { return total_; }

  int total_no_analysis_out_of_line_bad() NO_THREAD_SAFETY_ANALYSIS;

  int total_no_analysis_on_definition_bad();

  int total_unlock_in_between_no_analysis_bad() REQUIRES(mu_)
      NO_THREAD_SAFETY_ANALYSIS {
    mu_.unlock();
    int t = total_;
    mu_.lock();
    return t;
  }

  // the attribute is not inherited by callers
  int call_no_analysis_bad() { return total_no_analysis_bad(); }

  // nor by callees, whose bodies are checked through the method
  int call_helper_no_analysis_bad() NO_THREAD_SAFETY_ANALYSIS {
    std::lock_guard<std::mutex> lock(mu_);
    return helper_unlock_in_between();
  }

  // the lock that a callee requires is still checked at the call site, which
  // clang does not do in a method with no_thread_safety_analysis
  int call_locked_no_analysis_bad() NO_THREAD_SAFETY_ANALYSIS {
    return total_locked_ok();
  }

  // reported with --racerd-guardedby
  void reset_unlocked_bad() { total_ = 0; }

  int call_locked_without_lock_bad() { return total_locked_ok(); }

  int call_helper_unlock_in_between_bad() {
    std::lock_guard<std::mutex> lock(mu_);
    return helper_unlock_in_between();
  }

  int total_unlock_in_between_explicit_this_bad() REQUIRES(mu_);

 private:
  int helper_unlock_in_between() REQUIRES(mu_) {
    mu_.unlock();
    int t = total_;
    mu_.lock();
    return t;
  }

  Mutex mu_;
  Mutex other_mu_;
  int total_ GUARDED_BY(mu_) = 0;
};

int Registry::total_locked_out_of_line_ok() { return total_; }

int Registry::total_no_analysis_out_of_line_bad() { return total_; }

int Registry::total_no_analysis_on_definition_bad() NO_THREAD_SAFETY_ANALYSIS {
  return total_;
}

int Registry::total_unlock_in_between_redeclared_bad() REQUIRES(mu_) {
  mu_.unlock();
  int t = total_;
  mu_.lock();
  return t;
}

int Registry::total_unlock_in_between_explicit_this_bad() REQUIRES(this->mu_) {
  mu_.unlock();
  int t = total_;
  mu_.lock();
  return t;
}

class OnlyRequires {
 public:
  void set_locked(int v) REQUIRES(mu_) { x_ = v; }

  // The available set_locked body requires the receiver's mutex, so an
  // unlocked reader must be checked without a direct acquisition in this class.
  int get_unlocked_bad() { return x_; }

  void reset_unlocked_bad() { x_ = 0; }

 private:
  Mutex mu_;
  int x_ GUARDED_BY(mu_) = 0;
};

// only the writer at the head of a queue (not modelled) uses log_, which it
// does with mu_ released
class WriterQueue {
 public:
  void FP_write_ok(int v) {
    mu_.lock();
    pending_ = v;
    mu_.unlock();
    int log = log_;
    mu_.lock();
    pending_ = log;
    mu_.unlock();
  }

  void rotate_log_locked() REQUIRES(mu_) { log_++; }

 private:
  Mutex mu_;
  int pending_ GUARDED_BY(mu_) = 0;
  int log_ = 0;
};

// the locked write of a method with the attribute still races with the
// unlocked read
class LockedNoAnalysis {
 public:
  void set_no_analysis_ok(int v) NO_THREAD_SAFETY_ANALYSIS {
    std::lock_guard<std::mutex> lock(mu_);
    x_ = v;
  }

  int get_unlocked_bad() { return x_; }

 private:
  std::mutex mu_;
  int x_ = 0;
};

// a lock that RacerD does not model
class Spin {
 public:
  void enter() {
    while (flag_.test_and_set(std::memory_order_acquire)) {
    }
  }

  void leave() { flag_.clear(std::memory_order_release); }

 private:
  std::atomic_flag flag_ = ATOMIC_FLAG_INIT;
};

// the attribute only turns off the reports on the accesses of a method's own
// body when it uses no lock that RacerD knows and no guarded_by field
class SpinNoAnalysis {
 public:
  void set_ok(int v) {
    spin_.enter();
    std::lock_guard<Mutex> lock(mu_);
    x_ = v;
    spin_.leave();
  }

  // spin_ protects the read
  int get_no_analysis_ok() NO_THREAD_SAFETY_ANALYSIS {
    spin_.enter();
    int x = x_;
    spin_.leave();
    return x;
  }

  // the read races with set_ok
  int get_unlocked_bad() { return x_; }

  // the read races with set_ok, between the unlock and the lock
  int release_and_read_no_analysis_bad() REQUIRES(mu_)
      NO_THREAD_SAFETY_ANALYSIS {
    mu_.unlock();
    int x = x_;
    mu_.lock();
    return x;
  }

 private:
  Spin spin_;
  Mutex mu_;
  int x_ = 0;
};

// a callee that accesses the same field keeps the warnings of the method,
// whichever comes first and on either branch
class NoAnalysisCallees {
 public:
  void set_ok(int v) {
    std::lock_guard<std::mutex> lock(mu_);
    x_ = v;
    values_.push_back(v);
  }

  int direct_then_helper_no_analysis_bad() NO_THREAD_SAFETY_ANALYSIS {
    int direct = x_;
    return direct + read();
  }

  int helper_then_direct_no_analysis_bad() NO_THREAD_SAFETY_ANALYSIS {
    int indirect = read();
    return indirect + x_;
  }

  int branch_no_analysis_bad(bool helper) NO_THREAD_SAFETY_ANALYSIS {
    if (helper) {
      return read();
    }
    return x_;
  }

  // so does a modelled callee
  int size_no_analysis_bad() NO_THREAD_SAFETY_ANALYSIS {
    return values_.size();
  }

  int size_unlocked_bad() { return values_.size(); }

 private:
  int read() { return x_; }

  std::mutex mu_;
  int x_ = 0;
  std::vector<int> values_;
};

// whatever lock the callee holds: here one that the writer does not take
class NoAnalysisWrongMutex {
 public:
  void set_ok(int v) {
    std::lock_guard<std::mutex> lock(write_mu_);
    x_ = v;
  }

  int read_no_analysis_bad(bool helper) NO_THREAD_SAFETY_ANALYSIS {
    if (helper) {
      return read_under_wrong_mutex();
    }
    return x_;
  }

  int read_unlocked_bad() { return x_; }

 private:
  int read_under_wrong_mutex() {
    std::lock_guard<std::mutex> lock(read_mu_);
    return x_;
  }

  std::mutex write_mu_;
  std::mutex read_mu_;
  int x_ = 0;
};

// or the writer's lock on one branch only
class NoAnalysisConditionalLock {
 public:
  void set_ok(int v) {
    std::lock_guard<std::mutex> lock(mu_);
    x_ = v;
  }

  int read_no_analysis_bad(bool direct, bool take_lock)
      NO_THREAD_SAFETY_ANALYSIS {
    if (direct) {
      return x_;
    }
    if (take_lock) {
      mu_.lock();
    }
    int result = read();
    if (take_lock) {
      mu_.unlock();
    }
    return result;
  }

 private:
  int read() { return x_; }

  std::mutex mu_;
  int x_ = 0;
};

// so does a callee that may access the field through what the method passes to
// it: a reference, a pointer, this, or a lambda that captures one of them
class NoAnalysisReachable {
 public:
  void set_ok(int v) {
    std::lock_guard<std::mutex> lock(mu_);
    x_ = v;
  }

  int reference_no_analysis_bad() NO_THREAD_SAFETY_ANALYSIS {
    int indirect = read_reference(x_);
    return indirect + x_;
  }

  int pointer_no_analysis_bad() NO_THREAD_SAFETY_ANALYSIS {
    int indirect = read_pointer(&x_);
    return indirect + x_;
  }

  int receiver_no_analysis_bad() NO_THREAD_SAFETY_ANALYSIS {
    int indirect = read_through_lambda();
    return indirect + x_;
  }

  int lambda_reference_no_analysis_bad() NO_THREAD_SAFETY_ANALYSIS {
    const int& x = x_;
    int indirect = [&x] { return x; }();
    return indirect + x_;
  }

  int lambda_this_no_analysis_bad() NO_THREAD_SAFETY_ANALYSIS {
    int indirect = [this] { return x_; }();
    return indirect + x_;
  }

 private:
  static int read_reference(const int& x) { return x; }

  static int read_pointer(const int* x) { return *x; }

  // the access of the lambda is not in the summary of the method
  int read_through_lambda() {
    return [this] { return x_; }();
  }

  std::mutex mu_;
  int x_ = 0;
};

// or one that accesses another member of a union that overlaps the field
class NoAnalysisUnion {
 public:
  void set_ok(int v) {
    std::lock_guard<std::mutex> lock(mu_);
    record_.first.common = v;
  }

  int other_member_no_analysis_bad() NO_THREAD_SAFETY_ANALYSIS {
    int indirect = read_second();
    return indirect + record_.first.common;
  }

  int same_member_no_analysis_bad() NO_THREAD_SAFETY_ANALYSIS {
    int indirect = read_first();
    return indirect + record_.first.common;
  }

 private:
  // the common initial sequence of the active member can be read through any
  int read_second() { return record_.second.common; }

  int read_first() { return record_.first.common; }

  struct First {
    int common;
  };

  struct Second {
    int common;
    int rest;
  };

  union Record {
    First first;
    Second second;
  };

  std::mutex mu_;
  Record record_{{0}};
};

// a lock that RacerD does not model, eg because it is implemented in another
// translation unit
class __attribute__((capability("mutex"))) OpaqueMutex {
 public:
  void Lock() ACQUIRE();
  void Unlock() RELEASE();
};

class SCOPED_CAPABILITY OpaqueMutexLock {
 public:
  explicit OpaqueMutexLock(OpaqueMutex* mu) ACQUIRE(mu) : mu_(mu) {
    mu_->Lock();
  }
  ~OpaqueMutexLock() RELEASE() { mu_->Unlock(); }

 private:
  OpaqueMutex* mu_;
};

class OpaqueLock {
 public:
  void set_ok(int v) {
    OpaqueMutexLock lock(&mu_);
    x_ = v;
  }

  int get_ok() {
    OpaqueMutexLock lock(&mu_);
    return x_;
  }

  void increment_locked_ok() REQUIRES(mu_) { x_++; }

  int lock_unlock_ok() {
    mu_.Lock();
    int x = x_;
    mu_.Unlock();
    return x;
  }

  int get_unlocked_bad() { return x_; }

 private:
  OpaqueMutex mu_;
  int x_ GUARDED_BY(mu_) = 0;
};

// a guard defined in another translation unit
class SCOPED_CAPABILITY OpaqueGuard {
 public:
  explicit OpaqueGuard(std::mutex* mu) ACQUIRE(mu);
  ~OpaqueGuard() RELEASE();
};

// lock helpers defined in another translation unit
class Counter {
 public:
  void add() {
    std::lock_guard<std::mutex> lock(mu_);
    count_++;
  }

  int acquire_release_ok() {
    lock_helper();
    int n = count_;
    unlock_helper();
    return n;
  }

  int read_after_release_bad() {
    lock_helper();
    unlock_helper();
    return count_;
  }

  int try_acquire_ok() {
    if (try_lock_helper()) {
      int n = count_;
      unlock_helper();
      return n;
    }
    return 0;
  }

  int try_acquire_failed_bad() {
    if (!try_lock_helper()) {
      return count_;
    }
    unlock_helper();
    return 0;
  }

  int try_acquire_on_false_ok() {
    if (!try_lock_helper_returns_false()) {
      int n = count_;
      unlock_helper();
      return n;
    }
    return 0;
  }

  int scoped_capability_ok() {
    OpaqueGuard guard(&mu_);
    return count_;
  }

  int scoped_capability_destroyed_bad() {
    {
      OpaqueGuard guard(&mu_);
    }
    return count_;
  }

  void lock_helper() ACQUIRE(mu_);
  void unlock_helper() RELEASE(mu_);
  bool try_lock_helper() TRY_ACQUIRE(true, mu_);
  bool try_lock_helper_returns_false() TRY_ACQUIRE(false, mu_);

 private:
  std::mutex mu_;
  int count_ = 0;
};

template <typename T>
class Template {
 public:
  void set(T v) {
    std::lock_guard<std::mutex> lock(mu_);
    x_ = v;
  }

  T get() {
    std::lock_guard<std::mutex> lock(mu_);
    return get_locked_ok();
  }

  T get_locked_ok() REQUIRES(mu_) { return x_; }

 private:
  Mutex mu_;
  T x_;
};

void instantiate_template(Template<int>& t) {
  t.set(1);
  t.get();
}

struct Edit {
  void set_seq(int s) { seq_ = s; }
  int encode() const { return seq_; }
  int seq_ = 0;
};

// the caller owns the edit, and the protocol (not modelled) allows one caller
// at a time. Whether the edit is shared is a property of the call site, so the
// access is conditionally owned and deferred to a caller that shares one.
class Versions {
 public:
  void log_and_apply_ok(Edit* edit) REQUIRES(mu_) {
    edit->set_seq(last_seq_);
    mu_.unlock();
    int record = edit->encode();
    mu_.lock();
    last_record_ = record;
  }

 private:
  Mutex mu_;
  int last_seq_ GUARDED_BY(mu_) = 0;
  int last_record_ GUARDED_BY(mu_) = 0;
};

// clang checks calls through the base against its annotation, so overrides
// that do not repeat it are called with mu_ held
class Device {
 public:
  void start() {
    std::lock_guard<std::mutex> lock(mu_);
    set_enabled_locked_ok(true);
  }

  // not modelled: calls through the base are unknown to RacerD
  void FN_start_unlocked_bad() { set_enabled_locked_ok(true); }

 protected:
  virtual int set_enabled_locked_ok(bool on) REQUIRES(mu_) = 0;

  Mutex mu_;
};

class Camera : public Device {
 public:
  void reset() {
    std::lock_guard<std::mutex> lock(mu_);
    enabled_count_ = 0;
  }

  int call_locked_ok(bool on) REQUIRES(mu_) {
    return set_enabled_locked_ok(on);
  }

  int call_unlocked_bad(bool on) { return set_enabled_locked_ok(on); }

  int set_enabled_locked_ok(bool on) override {
    if (on) {
      enabled_count_++;
    }
    return enabled_count_;
  }

 private:
  int enabled_count_ GUARDED_BY(mu_) = 0;
};

class FrontCamera : public Camera {
 public:
  void reset_front() {
    std::lock_guard<std::mutex> lock(mu_);
    front_count_ = 0;
  }

  int set_enabled_locked_ok(bool on) override {
    front_count_++;
    return front_count_;
  }

 private:
  int front_count_ GUARDED_BY(mu_) = 0;
};

// only overrides are called through the base declaration: a method that hides
// a REQUIRES method without overriding it does not take its annotation
class Sensor {
 public:
  virtual void add_bad(int n) REQUIRES(mu_) = 0;

  void step_bad() REQUIRES(mu_) {}

 protected:
  Mutex mu_;
};

class Thermometer : public Sensor {
 public:
  void reset() {
    std::lock_guard<std::mutex> lock(mu_);
    count_ = 0;
  }

  void add_bad(long n) { count_ += n; }

  void step_bad() { count_++; }

 private:
  int count_ GUARDED_BY(mu_) = 0;
};

} // namespace thread_safety_annotations
