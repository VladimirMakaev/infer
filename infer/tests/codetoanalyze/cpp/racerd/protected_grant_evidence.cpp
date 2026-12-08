/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>
#include <thread>
#include <utility>

// A protected helper gets credit from callers outside the methods of its class in the file only
// when the one lock of its class is held at every call, on every path, on the helper's own object.
// Each _bad helper below has a call where that lock may not be held, and stays reported.
namespace protected_grant_evidence {

// The lock is taken only when the condition holds.
class ConditionalLock {
 public:
  void start(bool take_lock) {
    std::thread worker([this, take_lock] {
      std::unique_lock<std::mutex> lock(mutex_, std::defer_lock);
      if (take_lock) {
        lock.lock();
      }
      helper_bad();
    });
    worker.detach();
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 protected:
  int helper_bad() { return value_; }

 private:
  std::mutex mutex_;
  int value_ = 0;
};

// Moving a guard that never locked its mutex does not lock it.
class MovedDeferredGuard {
 public:
  void start() {
    std::thread worker([this] {
      std::unique_lock<std::mutex> deferred(mutex_, std::defer_lock);
      std::unique_lock<std::mutex> moved(std::move(deferred));
      helper_bad();
    });
    worker.detach();
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 protected:
  int helper_bad() { return value_; }

 private:
  std::mutex mutex_;
  int value_ = 0;
};

// The lambda holds a lock, but not the one that set() takes.
class UnrelatedLock {
 public:
  void start() {
    std::thread worker([this] {
      std::lock_guard<std::mutex> lock(other_mutex_);
      helper_bad();
    });
    worker.detach();
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(data_mutex_);
    value_ = value;
  }

 protected:
  int helper_bad() { return value_; }

 private:
  std::mutex data_mutex_, other_mutex_;
  int value_ = 0;
};

std::mutex global_mutex;

// The lambda holds the class's one mutex, but set() writes under a global one.
class FieldAndGlobalLock {
 public:
  void start() {
    std::thread worker([this] {
      std::lock_guard<std::mutex> lock(mutex_);
      helper_bad();
    });
    worker.detach();
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(global_mutex);
    value_ = value;
  }

 protected:
  int helper_bad() { return value_; }

 private:
  std::mutex mutex_;
  int value_ = 0;
};

// The same shape with one mutex, held at the helper's only call: credited.
class SameLock {
 public:
  void start() {
    std::thread worker([this] {
      std::lock_guard<std::mutex> lock(mutex_);
      helper_ok();
    });
    worker.detach();
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 protected:
  int helper_ok() { return value_; }

 private:
  std::mutex mutex_;
  int value_ = 0;
};

// The lambda locks, but a callee gives the lock back before the helper's call.
class ReleasedInCallee {
 public:
  void start() {
    std::thread worker([this] {
      mutex_.lock();
      release();
      helper_bad();
    });
    worker.detach();
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 protected:
  int helper_bad() { return value_; }

 private:
  void release() { mutex_.unlock(); }

  std::mutex mutex_;
  int value_ = 0;
};

// The private method is only called with the lock held, but it calls the helper on another object,
// whose lock is not held.
class RelayToOtherObject {
 public:
  int read() {
    std::lock_guard<std::mutex> lock(mutex_);
    return middle();
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 protected:
  int helper_bad() { return value_; }

 private:
  int middle() { return other_->helper_bad(); }

  RelayToOtherObject* other_ = nullptr;
  std::mutex mutex_;
  int value_ = 0;
};

// One caller holds the lock, a friend function reads the field directly and then calls the helper
// without it: the second call takes the credit away even though its access through the helper is
// the same as its direct one.
class MissingSite {
 public:
  void start() {
    std::thread worker([this] {
      std::lock_guard<std::mutex> lock(mutex_);
      helper_bad();
    });
    worker.detach();
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 protected:
  int helper_bad() { return value_; }

 private:
  std::mutex mutex_;
  int value_ = 0;

  friend int read_unlocked(MissingSite& object);
};

int read_unlocked(MissingSite& object) {
  const int direct = object.value_;
  return direct + object.helper_bad();
}

class __attribute__((capability("mutex"))) Capability {
 public:
  void lock() __attribute__((acquire_capability())) { mutex_.lock(); }
  void unlock() __attribute__((release_capability())) { mutex_.unlock(); }

 private:
  std::mutex mutex_;
};

Capability entry_lock;
std::mutex data_lock;
class ObservedWithContract;
int call_helper(ObservedWithContract& object)
    __attribute__((requires_capability(entry_lock)));

// The caller requires a lock on entry, gives it back, tests a guard of another lock in a scope it
// then leaves, and calls the helper with no lock held.
class ObservedWithContract {
 public:
  void set(int value) {
    std::lock_guard<std::mutex> lock(data_lock);
    value_ = value;
  }

 protected:
  int helper_bad() { return value_; }

 private:
  int value_ = 0;
  friend int call_helper(ObservedWithContract& object);
};

int call_helper(ObservedWithContract& object) {
  entry_lock.unlock();
  {
    std::unique_lock<std::mutex> lock(data_lock);
    if (!lock.owns_lock()) {
      entry_lock.lock();
      return 0;
    }
  }
  const int value = object.helper_bad();
  entry_lock.lock();
  return value;
}

int invoke_with_entry_lock(ObservedWithContract& object) {
  entry_lock.lock();
  const int value = call_helper(object);
  entry_lock.unlock();
  return value;
}

// A public method of a nested class reaches the helper through a private method and a lambda,
// without the lock: reported when the lambda takes the object as a parameter.
class ThroughLambdaParameter {
 public:
  int read() {
    std::lock_guard<std::mutex> lock(mutex_);
    return helper_bad();
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 protected:
  int helper_bad() { return value_; }

 private:
  std::mutex mutex_;
  int value_ = 0;

 public:
  struct Entry {
    ThroughLambdaParameter* owner;
    int entry() { return inner(); }

   private:
    int inner() {
      auto invoke = [](ThroughLambdaParameter* object) { return object->helper_bad(); };
      return invoke(owner);
    }
  };
};

// Known false negative: the same with a lambda that captures [this] and reads the owner from it.
// The access the lambda makes through the helper does not reach the summaries of the private
// method and of the public one, so nothing shows the public method reaching the helper unlocked.
class ThroughLambdaCapture {
 public:
  int read() {
    std::lock_guard<std::mutex> lock(mutex_);
    return FN_helper_bad();
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 protected:
  int FN_helper_bad() { return value_; }

 private:
  std::mutex mutex_;
  int value_ = 0;

 public:
  struct Entry {
    ThroughLambdaCapture* owner;
    int entry() { return inner(); }

   private:
    int inner() {
      auto invoke = [this] { return owner->FN_helper_bad(); };
      return invoke();
    }
  };
};

} // namespace protected_grant_evidence
