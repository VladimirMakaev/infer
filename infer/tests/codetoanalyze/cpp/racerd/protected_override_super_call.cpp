/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>

namespace protected_override_super_call {

// A protected virtual helper whose every caller holds the lock. A derived class overrides it and
// calls the base version. The override runs only where the helper is called, so the base body
// still runs under the caller's lock.
class SuperCall {
 public:
  void set(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    set_locked_ok(x);
  }

  int get() {
    std::lock_guard<std::mutex> lock(mutex_);
    return x_;
  }

 protected:
  virtual void set_locked_ok(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_;
  int last_;
};

class SuperCallDerived : public SuperCall {
 protected:
  void set_locked_ok(int x) override { SuperCall::set_locked_ok(x + 1); }
};

// Two levels of overrides, each calling the one above it.
class TwoLevels {
 public:
  void set(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    set_locked_ok(x);
  }

  int get() {
    std::lock_guard<std::mutex> lock(mutex_);
    return x_;
  }

 protected:
  virtual void set_locked_ok(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_;
  int last_;
};

class TwoLevelsMiddle : public TwoLevels {
 protected:
  void set_locked_ok(int x) override { TwoLevels::set_locked_ok(x + 1); }
};

class TwoLevelsLeaf : public TwoLevelsMiddle {
 protected:
  void set_locked_ok(int x) override { TwoLevelsMiddle::set_locked_ok(x + 1); }
};

// The override calls another helper of the base class instead of the base version. It still runs
// only where the overridden helper is called, under the lock.
class SiblingCall {
 public:
  void notify() {
    std::lock_guard<std::mutex> lock(mutex_);
    on_change();
  }

  void set(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    record_ok(x);
  }

  int get() {
    std::lock_guard<std::mutex> lock(mutex_);
    return x_;
  }

 protected:
  virtual void on_change() { changes_++; }
  void record_ok(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_;
  int last_;
  int changes_;
};

class SiblingCallDerived : public SiblingCall {
 protected:
  void on_change() override { record_ok(0); }
};

// Known FP: the base hook has an empty body, so no access records its locked call site and it is
// never credited. The override therefore cannot inherit a credit and still counts as an unlocked
// caller of the helper.
class EmptyHook {
 public:
  void notify() {
    std::lock_guard<std::mutex> lock(mutex_);
    on_change();
  }

  void set(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    FP_record_ok(x);
  }

  int get() {
    std::lock_guard<std::mutex> lock(mutex_);
    return x_;
  }

 protected:
  virtual void on_change() {}
  void FP_record_ok(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_;
  int last_;
};

class EmptyHookDerived : public EmptyHook {
 protected:
  void on_change() override { FP_record_ok(0); }
};

// The override is also called by name from a public method that holds no lock, so the base
// version runs unlocked.
class CalledByName {
 public:
  void set(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    set_locked_bad(x);
  }

  int get() {
    std::lock_guard<std::mutex> lock(mutex_);
    return x_;
  }

 protected:
  virtual void set_locked_bad(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_;
  int last_;
};

class CalledByNameDerived : public CalledByName {
 public:
  void set_unlocked(int x) { set_locked_bad(x); }

 protected:
  void set_locked_bad(int x) override { CalledByName::set_locked_bad(x + 1); }
};

// The override gives the lock back around the base call.
class ReleasingOverride {
 public:
  void set(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    set_locked_bad(x);
  }

  int get() {
    std::lock_guard<std::mutex> lock(mutex_);
    return x_;
  }

 protected:
  virtual void set_locked_bad(int x) {
    last_ = x_;
    x_ = x;
  }
  std::mutex mutex_;

 private:
  int x_;
  int last_;
};

class ReleasingOverrideDerived : public ReleasingOverride {
 protected:
  void set_locked_bad(int x) override {
    mutex_.unlock();
    ReleasingOverride::set_locked_bad(x);
    mutex_.lock();
  }
};

// A public override can be called by anyone, with no lock.
class PublicOverride {
 public:
  void set(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    set_locked_bad(x);
  }

  int get() {
    std::lock_guard<std::mutex> lock(mutex_);
    return x_;
  }

 protected:
  virtual void set_locked_bad(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_;
  int last_;
};

class PublicOverrideDerived : public PublicOverride {
 public:
  void set_locked_bad(int x) override { PublicOverride::set_locked_bad(x + 1); }
};

// A derived class that does not override the helper calls it with no lock, so the helper loses
// its credit. On an object of the leaf class that call dispatches to the leaf's override, which
// then runs unlocked, and so does the other helper it calls.
class DispatchedUnlocked {
 public:
  void step() {
    std::lock_guard<std::mutex> lock(mutex_);
    on_step_bad();
  }

  void set(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    record_bad(x);
  }

  int get() {
    std::lock_guard<std::mutex> lock(mutex_);
    return x_ + steps_;
  }

 protected:
  virtual void on_step_bad() { steps_++; }
  void record_bad(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_;
  int last_;
  int steps_;
};

class DispatchedUnlockedMiddle : public DispatchedUnlocked {
 public:
  void step_unlocked() { on_step_bad(); }
};

class DispatchedUnlockedLeaf : public DispatchedUnlockedMiddle {
 protected:
  void on_step_bad() override { record_bad(0); }
};

// The override also overrides a method of a second base, which calls it with no lock. That call
// dispatches to the override, which then runs the first base's helper unlocked.
class MultipleBases {
 public:
  void step() {
    std::lock_guard<std::mutex> lock(mutex_);
    on_step();
  }

  void set(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    record_bad(x);
  }

  int get() {
    std::lock_guard<std::mutex> lock(mutex_);
    return x_ + steps_;
  }

 protected:
  virtual void on_step() { steps_++; }
  void record_bad(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_;
  int last_;
  int steps_;
};

class UnlockedStepper {
 public:
  void step_unlocked() { on_step(); }

 protected:
  virtual void on_step() {}
};

class MultipleBasesDerived : public MultipleBases, public UnlockedStepper {
 protected:
  void on_step() override { record_bad(0); }
};

} // namespace protected_override_super_call
