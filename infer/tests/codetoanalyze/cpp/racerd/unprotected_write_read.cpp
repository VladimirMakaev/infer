/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>

// An unprotected read races with an unprotected write of the same field when one of the two
// methods runs in a concurrent context, i.e. it takes a lock.
namespace unprotected_write_read {

// A callback is installed without a lock and fired from a method that takes the lock only for
// its own bookkeeping, so the callback can be replaced while it is being read.
class Dispatcher {
 public:
  void set_callback(void (*callback)(int)) { callback_ = callback; }

  void dispatch_bad(int event) {
    {
      std::lock_guard<std::mutex> lock(mutex_);
      last_event_ = event;
    }
    if (callback_ != nullptr) {
      callback_(event);
    }
  }

 private:
  std::mutex mutex_;
  int last_event_ = 0;
  void (*callback_)(int) = nullptr;
};

// both methods take the lock, and both access the field outside of it
class BothConcurrent {
 public:
  void write(int value) {
    {
      std::lock_guard<std::mutex> lock(mutex_);
      generation_++;
    }
    value_ = value;
  }

  int read_bad() {
    {
      std::lock_guard<std::mutex> lock(mutex_);
      generation_++;
    }
    return value_;
  }

 private:
  std::mutex mutex_;
  int generation_ = 0;
  int value_ = 0;
};

// the write is in a method that takes the lock; the getter takes none
class UnlockedGetter {
 public:
  void write(int value) {
    {
      std::lock_guard<std::mutex> lock(mutex_);
      generation_++;
    }
    value_ = value;
  }

  int get_bad() { return value_; }

 private:
  std::mutex mutex_;
  int generation_ = 0;
  int value_ = 0;
};

// the read and the write of the increment are both outside of the lock
class Counter {
 public:
  void increment_bad() {
    {
      std::lock_guard<std::mutex> lock(mutex_);
      generation_++;
    }
    count_++;
  }

 private:
  std::mutex mutex_;
  int generation_ = 0;
  int count_ = 0;
};

// neither method that accesses the field touches a lock, so nothing suggests that they run
// concurrently, even though another method of the class does
class NoLockInEither {
 public:
  void set(int value) { value_ = value; }

  int get_ok() { return value_; }

  void bump() {
    std::lock_guard<std::mutex> lock(mutex_);
    generation_++;
  }

 private:
  std::mutex mutex_;
  int generation_ = 0;
  int value_ = 0;
};

// the field is written only by the constructor, which owns the object
class WrittenAtConstruction {
 public:
  explicit WrittenAtConstruction(int value) : value_(value) {}

  int read_ok() {
    {
      std::lock_guard<std::mutex> lock(mutex_);
      generation_++;
    }
    return value_;
  }

 private:
  std::mutex mutex_;
  int generation_ = 0;
  int value_;
};

// the write under the lock is the one named, as before, whichever writer comes first by name
// or by position; it goes through a helper, which shows in the write trace
class LockedWriterSortsFirst {
 public:
  void assign_locked(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    set(value);
  }

  void store_unlocked(int value) {
    {
      std::lock_guard<std::mutex> lock(mutex_);
      generation_++;
    }
    value_ = value;
  }

  int read_bad() { return value_; }

 private:
  void set(int value) { value_ = value; }

  std::mutex mutex_;
  int generation_ = 0;
  int value_ = 0;
};

class UnlockedWriterSortsFirst {
 public:
  void assign_unlocked(int value) {
    {
      std::lock_guard<std::mutex> lock(mutex_);
      generation_++;
    }
    value_ = value;
  }

  void store_locked(int value) {
    std::lock_guard<std::mutex> lock(mutex_);
    set(value);
  }

  int read_bad() { return value_; }

 private:
  void set(int value) { value_ = value; }

  std::mutex mutex_;
  int generation_ = 0;
  int value_ = 0;
};

} // namespace unprotected_write_read
