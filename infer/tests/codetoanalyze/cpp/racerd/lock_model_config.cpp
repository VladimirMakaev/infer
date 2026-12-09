/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A mutex known to the analysis only through the "lock-model" entry for
// [lock_model_config::ConfiguredMutex] in this directory's .inferconfig. None of
// its methods has a body or a thread safety attribute, so every lock effect below
// comes from that configuration. [UnmodelledMutex] is the same class without a
// configuration entry: its calls are unknown, and the same code reports nothing.

namespace lock_model_config {

class ConfiguredMutex {
 public:
  void acquire();
  void release();
  // true on success
  bool try_acquire();
  // zero on success
  int timed_acquire(int timeout_ms);
};

class UnmodelledMutex {
 public:
  void acquire();
  void release();
  bool try_acquire();
  int timed_acquire(int timeout_ms);
};

class Counter {
 public:
  void increment() {
    mutex_.acquire();
    count_++;
    mutex_.release();
  }

  int get_count_bad() { return count_; }

  int get_count_ok() {
    mutex_.acquire();
    int count = count_;
    mutex_.release();
    return count;
  }

  void try_increment_ok() {
    if (mutex_.try_acquire()) {
      count_++;
      mutex_.release();
    }
  }

  void failed_try_increment_bad() {
    if (!mutex_.try_acquire()) {
      count_++;
    } else {
      mutex_.release();
    }
  }

  void timed_increment_ok() {
    if (mutex_.timed_acquire(100) == 0) {
      count_++;
      mutex_.release();
    }
  }

  void failed_timed_increment_bad() {
    if (mutex_.timed_acquire(100) != 0) {
      count_++;
    }
  }

  void increment_after_release_bad() {
    mutex_.acquire();
    mutex_.release();
    count_++;
  }

 private:
  ConfiguredMutex mutex_;
  int count_;
};

// the same accesses as [Counter] under a mutex that has no lock model
class UnmodelledCounter {
 public:
  void increment() {
    mutex_.acquire();
    count_++;
    mutex_.release();
  }

  int get_count_ok() { return count_; }

  void failed_try_increment_ok() {
    if (!mutex_.try_acquire()) {
      count_++;
    } else {
      mutex_.release();
    }
  }

  void failed_timed_increment_ok() {
    if (mutex_.timed_acquire(100) != 0) {
      count_++;
    }
  }

 private:
  UnmodelledMutex mutex_;
  int count_;
};
} // namespace lock_model_config
