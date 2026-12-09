/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <condition_variable>
#include <functional>
#include <memory>
#include <mutex>
#include <thread>
#include <vector>

// A lambda capturing this that starts a thread, or that is published (stored in a member of a
// shared object or in a global) as a callback, runs in parallel with the methods of the class. It
// is reported on for its own accesses. A lambda only called, passed to a call that does not keep
// it, or kept where nothing can call it concurrently, is not one.
namespace stored_lambdas {

class FunctionMember_bad {
 public:
  void install() {
    callback_ = [this]() { return value_; };
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 private:
  std::mutex mutex_;
  int value_ = 0;
  std::function<int()> callback_;
};

// A callback stored through std::make_unique: it takes another lock for its own state, then reads
// and calls the listener without the lock that protects the listener.
class Listener {
 public:
  virtual ~Listener() = default;
  virtual void on_change(int count) = 0;
};

class UniquePtrCallback_bad {
 public:
  using Callback = std::function<void(int)>;

  void enable() {
    remote_ = std::make_unique<Callback>([this](int count) {
      {
        std::lock_guard<std::mutex> lock(meta_mutex_);
        meta_ = count;
      }
      if (listener_ != nullptr) {
        listener_->on_change(count);
      }
    });
  }

  void set_listener(Listener* listener) {
    std::lock_guard<std::mutex> lock(listener_mutex_);
    listener_ = listener;
  }

 private:
  std::mutex listener_mutex_;
  Listener* listener_ = nullptr;
  std::mutex meta_mutex_;
  int meta_ = 0;
  std::unique_ptr<Callback> remote_;
};

class ThreadMember_bad {
 public:
  void start() {
    thread_ = std::thread([this]() { sink(count_); });
  }

  void add() {
    std::lock_guard<std::mutex> lock(mutex_);
    count_++;
  }

 private:
  static void sink(int);
  std::mutex mutex_;
  int count_ = 0;
  std::thread thread_;
};

class ConstructorInit_bad {
 public:
  ConstructorInit_bad() : poll_([this]() { return ready_; }) {}

  void set_ready() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 private:
  std::mutex mutex_;
  bool ready_ = false;
  std::function<bool()> poll_;
};

class MovedIntoMember_bad {
 public:
  void install() {
    std::function<int()> callback = [this]() { return value_; };
    callback_ = std::move(callback);
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 private:
  std::mutex mutex_;
  int value_ = 0;
  std::function<int()> callback_;
};

// Known false negative: the callback writes under the lock and the method reads without it, but a
// callback is reported on for its own accesses only. As the only writer, a callback often holds a
// lock of its own that protects something else.
class CallbackWrites {
 public:
  void install() {
    callback_ = [this](int value) {
      std::lock_guard<std::mutex> lock(mutex_);
      value_ = value;
    };
  }

  int FN_get_bad() { return value_; }

 private:
  std::mutex mutex_;
  int value_ = 0;
  std::function<void(int)> callback_;
};

// Control: reported without the callback, for the write of the method.
class CallbackAndMethodWrite {
 public:
  void install() {
    callback_ = [this](int value) {
      std::lock_guard<std::mutex> lock(mutex_);
      value_ = value;
    };
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    store(value);
  }

  int get_bad() { return value_; }

 private:
  void store(int value) { value_ = value; }
  std::mutex mutex_;
  int value_ = 0;
  std::function<void(int)> callback_;
};

// Taking the lock in helpers leaves set() without a concurrent context of its own, so nothing
// would race with its write but for the callback, which may run in parallel with it. Known false
// negative, as without the callback: the methods are reported as they were, so not FN_get_bad.
class LockedThroughHelpers_bad {
 public:
  void install() {
    callback_ = [this]() { return value_; };
  }

  void set(int value) {
    lock();
    value_ = value;
    unlock();
  }

  int FN_get_bad() { return value_; }

 private:
  void lock() { mutex_.lock(); }
  void unlock() { mutex_.unlock(); }
  std::mutex mutex_;
  int value_ = 0;
  std::function<int()> callback_;
};

// What the creator writes before creating the closure happens before the thread runs.
class InitializedBeforeStart_ok {
 public:
  void start(int config) {
    std::lock_guard<std::mutex> lock(mutex_);
    config_ = config;
    thread_ = std::thread([this]() { sink(config_); });
  }

 private:
  static void sink(int);
  std::mutex mutex_;
  int config_ = 0;
  std::thread thread_;
};

class WrittenAfterStart_bad {
 public:
  void start() {
    thread_ = std::thread([this]() { sink(value_); });
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = 1;
  }

 private:
  static void sink(int);
  std::mutex mutex_;
  int value_ = 0;
  std::thread thread_;
};

// The write is after the thread starts in every execution, although before it in the text.
class WrittenAfterStartByJump_bad {
 public:
  void start(int value) {
    goto launch;
  write:
    {
      std::lock_guard<std::mutex> lock(mutex_);
      value_ = value;
    }
    return;
  launch:
    thread_ = std::thread([this]() { sink(value_); });
    goto write;
  }

 private:
  static void sink(int);
  std::mutex mutex_;
  int value_ = 0;
  std::thread thread_;
};

// The write of the next iteration races with the detached thread of the previous one.
class RepeatedStart_bad {
 public:
  void start(int value) {
    for (int i = 0; i < 2; ++i) {
      {
        std::lock_guard<std::mutex> lock(mutex_);
        value_ = value;
      }
      std::thread([this]() { sink(value_); }).detach();
    }
  }

 private:
  static void sink(int);
  std::mutex mutex_;
  int value_ = 0;
};

// The lock held while starting the thread does not protect the thread.
class LockHeldAtStart_bad {
 public:
  void start() {
    std::lock_guard<std::mutex> lock(mutex_);
    thread_ = std::thread([this]() { sink(value_); });
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 private:
  static void sink(int);
  std::mutex mutex_;
  int value_ = 0;
  std::thread thread_;
};

class ThreadThroughReference_bad {
 public:
  void start() {
    auto& thread = thread_;
    thread = std::thread([this]() { sink(value_); });
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 private:
  static void sink(int);
  std::mutex mutex_;
  int value_ = 0;
  std::thread thread_;
};

struct Slots {
  std::function<int()> callback;
};

extern Slots shared_slots;

class PublishedInGlobal_bad {
 public:
  void install() {
    shared_slots.callback = [this]() { return value_; };
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 private:
  std::mutex mutex_;
  int value_ = 0;
};

class PublishedThroughReference_bad {
 public:
  void install() {
    auto& slot = callback;
    slot = [this]() { return value_; };
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

  std::function<int()> callback;

 private:
  std::mutex mutex_;
  int value_ = 0;
};

// The class calls its private callback only with the lock held, on its callers' threads.
class CalledUnderLock_ok {
 public:
  void install() {
    std::lock_guard<std::mutex> lock(mutex_);
    callback_ = [this]() { return value_; };
  }

  int call() {
    std::lock_guard<std::mutex> lock(mutex_);
    return callback_();
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 private:
  std::mutex mutex_;
  int value_ = 0;
  std::function<int()> callback_;
};

// Overwritten before anything can see it.
class ClearedAtOnce_ok {
 public:
  void install() {
    std::lock_guard<std::mutex> lock(mutex_);
    callback_ = [this]() { return value_; };
    callback_ = nullptr;
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 private:
  std::mutex mutex_;
  int value_ = 0;
  std::function<int()> callback_;
};

// A class parameter passed by value is the method's own copy.
class StoredInParameterCopy_ok {
 public:
  void install(Slots copy) {
    copy.callback = [this]() { return value_; };
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 private:
  std::mutex mutex_;
  int value_ = 0;
};

template <class F>
std::unique_ptr<int> drop_callback(F&&) {
  return {};
}

// The result of the call does not keep the closure.
class UnrelatedResult_ok {
 public:
  void install() {
    result_ = drop_callback([this]() { return value_; });
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 private:
  std::mutex mutex_;
  int value_ = 0;
  std::unique_ptr<int> result_;
};

// Only the other field of the local is published.
class OtherLocalField_ok {
  struct Pair {
    std::function<int()> first;
    std::function<int()> second;
  };

 public:
  void install() {
    Pair local;
    local.first = [this]() { return value_; };
    local.second = []() { return 0; };
    callback_ = std::move(local.second);
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 private:
  std::mutex mutex_;
  int value_ = 0;
  std::function<int()> callback_;
};

class __attribute__((capability("mutex"))) ExternalMutex;
extern ExternalMutex* external_mutex;

// The callback is overwritten at once, and the methods are reported as without it.
class MethodsUnchanged {
 public:
  void set(int value) __attribute__((requires_capability(external_mutex))) { value_ = value; }

  int get_ok() { return value_; }

  void reset() {
    callback_ = [this]() { return value_; };
    callback_ = nullptr;
  }

 private:
  int value_ = 0;
  std::function<int()> callback_;
};

class CallbackLocks_ok {
 public:
  void install() {
    callback_ = [this]() {
      std::lock_guard<std::mutex> lock(mutex_);
      return value_;
    };
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 private:
  std::mutex mutex_;
  int value_ = 0;
  std::function<int()> callback_;
};

// [*this] captures a copy of the object.
class CopyCaptured_ok {
 public:
  void install() {
    callback_ = [*this]() { return value_; };
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

  CopyCaptured_ok() = default;
  CopyCaptured_ok(const CopyCaptured_ok& other) : value_(other.value_) {}

 private:
  std::mutex mutex_;
  int value_ = 0;
  std::function<int()> callback_;
};

class CalledInPlace_ok {
 public:
  int get() {
    std::lock_guard<std::mutex> lock(mutex_);
    auto read = [this]() { return value_; };
    return read();
  }

  int get_through_local_function() {
    std::lock_guard<std::mutex> lock(mutex_);
    std::function<int()> read = [this]() { return value_; };
    return read();
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 private:
  std::mutex mutex_;
  int value_ = 0;
};

class ConditionPredicate_ok {
 public:
  void wait() {
    std::unique_lock<std::mutex> lock(mutex_);
    condition_.wait(lock, [this]() { return ready_; });
  }

  void set() {
    std::lock_guard<std::mutex> lock(mutex_);
    ready_ = true;
  }

 private:
  std::mutex mutex_;
  std::condition_variable condition_;
  bool ready_ = false;
};

class Algorithm_ok {
 public:
  int count(const std::vector<int>& values) {
    std::lock_guard<std::mutex> lock(mutex_);
    return std::count_if(values.begin(), values.end(), [this](int value) {
      return value == target_;
    });
  }

  void set(int target) {
    std::lock_guard<std::mutex> lock(mutex_);
    target_ = target;
  }

 private:
  std::mutex mutex_;
  int target_ = 0;
};

// Control: reported without any lambda.
class NoLambda {
 public:
  int get_bad() { return value_; }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 private:
  std::mutex mutex_;
  int value_ = 0;
};

class Executor {
 public:
  void add(std::function<void()> task);
};

// Known false negative: the executor stores the task, but only a closure stored by the procedure
// creating it counts.
class FN_PassedToExecutor_bad {
 public:
  void schedule() {
    executor_->add([this]() { sink(value_); });
  }

  void set(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = value;
  }

 private:
  static void sink(int);
  Executor* executor_;
  std::mutex mutex_;
  int value_ = 0;
};

} // namespace stored_lambdas
