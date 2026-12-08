/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>

// Callers of a protected helper that are not methods of its class: a nested class's forwarder
// and a friend function. A protected helper is credited with its callers' lock when the
// methods of the class that call it hold the lock.
namespace protected_other_callers {

// The nested forwarder is called by nobody here, but it is a public method of a public type: any
// code holding the object can call it, so the helper races with post().
class UncalledForwarder {
 public:
  struct Data {
    void push(int x) { owner->push_bad(x); }
    UncalledForwarder* owner;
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

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// A public method of the class calls the forwarder without the lock, so the helper runs
// unprotected: the call is the forwarder's, and it is on the method's trace.
class CalledForwarder {
 public:
  struct Data {
    void push(int x) { owner->push_bad(x); }
    CalledForwarder* owner;
  };

  void post(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    push_bad(x);
  }

  void post_unlocked(int x) { data_.push(x); }

 protected:
  virtual void push_bad(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  Data data_;
  int x_ = 0;
  int last_ = 0;
};

// Known false negative: a friend function calls the helper without the lock, racing with set().
class FriendCaller {
  friend int read_unlocked(FriendCaller& state);

 public:
  int read_locked() {
    std::lock_guard<std::mutex> lock(mutex_);
    return FN_read_helper_bad();
  }

  void set(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    x_ = x;
  }

 protected:
  int FN_read_helper_bad() { return x_; }

 private:
  std::mutex mutex_;
  int x_ = 0;
};

int read_unlocked(FriendCaller& state) { return state.FN_read_helper_bad(); }

// Control: a public method of the class calls the helper without the lock, which is reported
// on the method and on the helper.
class DirectUnlocked {
 public:
  int read_unlocked_bad() { return read_helper_bad(); }

  int read_locked() {
    std::lock_guard<std::mutex> lock(mutex_);
    return read_helper_bad();
  }

  void set(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    x_ = x;
  }

 protected:
  int read_helper_bad() { return x_; }

 private:
  std::mutex mutex_;
  int x_ = 0;
};

} // namespace protected_other_callers
