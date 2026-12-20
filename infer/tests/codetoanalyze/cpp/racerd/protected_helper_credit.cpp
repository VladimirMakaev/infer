/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A protected helper whose callers all hold the lock does not report its own
// unlocked accesses. What the helper does to a whole global never changes which
// calls of it are seen: a call from the constructor stays unseen, and a lock the
// helper takes around a global write is not a lock held by its caller.
namespace std {
struct __attribute__((capability("mutex"))) mutex {
  mutex();
  void lock();
  void unlock();
};
template <class M>
struct lock_guard {
  explicit lock_guard(M&);
  ~lock_guard();
};
} // namespace std

namespace protected_helper_credit {

int gVerbose;
int sink(int);

class HelperReadsGlobal {
  std::mutex mutex_;
  int value_;

 public:
  HelperReadsGlobal() : value_(0) { init_ok(); }
  void reinit() {
    std::lock_guard<std::mutex> l(mutex_);
    init_ok();
  }
  void set(int v) {
    std::lock_guard<std::mutex> l(mutex_);
    value_ = v;
  }

 protected:
  void init_ok() {
    if (gVerbose > 0) {
      sink(1);
    }
    sink(value_);
  }
};

class HelperFieldsOnly {
  std::mutex mutex_;
  int value_;

 public:
  HelperFieldsOnly() : value_(0) { init_ok(); }
  void reinit() {
    std::lock_guard<std::mutex> l(mutex_);
    init_ok();
  }
  void set(int v) {
    std::lock_guard<std::mutex> l(mutex_);
    value_ = v;
  }

 protected:
  void init_ok() { sink(value_); }
};

// a public method calls the helper without the lock
class HelperUnlockedCaller {
  std::mutex mutex_;
  int value_;

 public:
  void reinit() {
    std::lock_guard<std::mutex> l(mutex_);
    init_bad();
  }
  void set(int v) {
    std::lock_guard<std::mutex> l(mutex_);
    value_ = v;
  }
  void refresh_bad() { init_bad(); }

 protected:
  void init_bad() { sink(value_); }
};

std::mutex gStatsMutex;
int gCalls;

// The helper counts its calls under a global mutex and is called without the
// lock. The caller reads the same field first, so the helper's read is not
// seen at the call; its own locked write must not earn it the lock.
class HelperLocksInside {
  std::mutex mutex_;
  int value_;

 public:
  void set(int v) {
    std::lock_guard<std::mutex> l(mutex_);
    value_ = v;
  }
  int update_bad() {
    int v = value_;
    return v + helper_bad();
  }

 protected:
  int helper_bad() {
    {
      std::lock_guard<std::mutex> l(gStatsMutex);
      gCalls = 1;
    }
    return value_;
  }
};

// the same helper, with every caller holding the lock
class HelperLocksInsideLockedCaller {
  std::mutex mutex_;
  int value_;

 public:
  void set(int v) {
    std::lock_guard<std::mutex> l(mutex_);
    value_ = v;
  }
  int update() {
    std::lock_guard<std::mutex> l(mutex_);
    return helper_ok();
  }

 protected:
  int helper_ok() {
    {
      std::lock_guard<std::mutex> l(gStatsMutex);
      gCalls = 1;
    }
    return value_;
  }
};

// The only caller holds the lock, and its own earlier read of the field stands
// for the helper's read; the helper's locked write is to a field.
class CallerAndHelperBothLock final {
  std::mutex mutex_;
  int value_;
  int stats_;

 public:
  void write(int n) {
    std::lock_guard<std::mutex> l(mutex_);
    value_ = n;
  }
  int read() {
    std::lock_guard<std::mutex> l(mutex_);
    int copy = value_;
    return copy + helper_ok();
  }

 protected:
  int helper_ok() {
    {
      std::lock_guard<std::mutex> l(gStatsMutex);
      stats_ = 1;
    }
    return value_;
  }
};

// a private constructor calls the helper on a peer, without the lock
class CopyFromPeer {
  std::mutex mutex_;
  int value_;

 public:
  CopyFromPeer() : value_(0) {}
  void write(int n) {
    std::lock_guard<std::mutex> l(mutex_);
    value_ = n;
  }
  int read() {
    std::lock_guard<std::mutex> l(mutex_);
    return read_peer_bad();
  }
  friend int copy_from_peer(CopyFromPeer&);

 protected:
  int read_peer_bad() { return value_; }

 private:
  explicit CopyFromPeer(CopyFromPeer* peer) : value_(peer->read_peer_bad()) {}
};

int copy_from_peer(CopyFromPeer& peer) {
  CopyFromPeer copy(&peer);
  return copy.value_;
}

} // namespace protected_helper_credit
