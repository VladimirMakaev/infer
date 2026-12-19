/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>
#include <thread>

// A protected helper called by one public method of its class, and by nothing else, is part of
// that method: the method has the helper's unprotected accesses as its own and is reported on
// them. A row on the helper repeats the same race at the helper's line.
namespace protected_sole_caller {

void use(int);

// The callback writes under the lock and reads through the helper after releasing it. The race is
// reported once, on the callback.
class SoleCaller {
 public:
  void on_event_bad(int n) {
    {
      std::lock_guard<std::mutex> lock(mutex_);
      count_ = n;
    }
    report_ok();
  }

 protected:
  void report_ok() { use(count_); }

 private:
  std::mutex mutex_;
  int count_ = 0;
};

// The same through a chain of helpers, each with one caller.
class SoleCallerChain {
 public:
  void on_event_bad(int n) {
    {
      std::lock_guard<std::mutex> lock(mutex_);
      count_ = n;
    }
    process_ok();
  }

 protected:
  void process_ok() { report_ok(); }
  void report_ok() { use(count_); }

 private:
  std::mutex mutex_;
  int count_ = 0;
};

// A derived class calls the helper too. It takes no lock, so none of its methods is reported, and
// the helper's row is the only report of that call.
class DerivedCaller {
 public:
  void on_event_bad(int n) {
    {
      std::lock_guard<std::mutex> lock(mutex_);
      count_ = n;
    }
    report_bad();
  }

 protected:
  void report_bad() { use(count_); }

 private:
  std::mutex mutex_;
  int count_ = 0;
};

class DerivedPoller : public DerivedCaller {
 public:
  void poll() { report_bad(); }
};

// A friend function calls the helper.
class FriendCaller {
 public:
  void on_event_bad(int n) {
    {
      std::lock_guard<std::mutex> lock(mutex_);
      count_ = n;
    }
    report_bad();
  }

 protected:
  void report_bad() { use(count_); }

 private:
  friend void poll_friend(FriendCaller& caller);
  std::mutex mutex_;
  int count_ = 0;
};

void poll_friend(FriendCaller& caller) { caller.report_bad(); }

// A lambda of the class calls the helper, on a thread of its own.
class LambdaCaller {
 public:
  void on_event_bad(int n) {
    {
      std::lock_guard<std::mutex> lock(mutex_);
      count_ = n;
    }
    report_bad();
  }

  void start() {
    std::thread worker([this]() { report_bad(); });
    worker.detach();
  }

 protected:
  void report_bad() { use(count_); }

 private:
  std::mutex mutex_;
  int count_ = 0;
};

// Two methods of the class call the helper.
class TwoCallers {
 public:
  void on_event_bad(int n) {
    {
      std::lock_guard<std::mutex> lock(mutex_);
      count_ = n;
    }
    report_bad();
  }

  void on_tick_bad() { report_bad(); }

 protected:
  void report_bad() { use(count_); }

 private:
  std::mutex mutex_;
  int count_ = 0;
};

// A virtual helper may be overridden, and called through the base from anywhere.
class VirtualHelper {
 public:
  void on_event_bad(int n) {
    {
      std::lock_guard<std::mutex> lock(mutex_);
      count_ = n;
    }
    report_bad();
  }

 protected:
  virtual void report_bad() { use(count_); }

 private:
  std::mutex mutex_;
  int count_ = 0;
};

// The only caller calls the helper on another object. Its access is to that object's field, on
// which it is not reported, so the helper's row is the only report.
class OtherObject {
 public:
  void forward_ok(int n, OtherObject* other) {
    {
      std::lock_guard<std::mutex> lock(mutex_);
      count_ = n;
    }
    other->report_bad();
  }

 protected:
  void report_bad() { use(count_); }

 private:
  std::mutex mutex_;
  int count_ = 0;
};

// The helper takes the lock on one path, and neither its caller nor the writer takes one, so the
// helper is the only concurrent context at the location. Without its row the location would have
// none, and the caller's row would go too.
class HelperIsConcurrent {
 public:
  void set_ok(int n) { write_locked(n); }

  void on_event_bad() { report_bad(false); }

 protected:
  void report_bad(bool flush) {
    use(count_);
    if (flush) {
      std::lock_guard<std::mutex> lock(mutex_);
      flushed_ = true;
    }
  }

 private:
  void write_locked(int n) {
    if (n > 0) {
      std::lock_guard<std::mutex> lock(mutex_);
      count_ = n;
    }
  }

  std::mutex mutex_;
  int count_ = 0;
  bool flushed_ = false;
};

} // namespace protected_sole_caller
