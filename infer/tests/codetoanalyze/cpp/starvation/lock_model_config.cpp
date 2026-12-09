/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Mutexes known to the analysis only through the "lock-model" entries for
// [lock_model_config::ConfiguredMutex] ("recursive": false) and
// [lock_model_config::ConfiguredRecursiveMutex] ("recursive": true) in this
// directory's .inferconfig. Their methods have no body and no thread safety
// attribute, so every lock effect comes from that configuration. The same
// code on the unconfigured twin [UnmodelledMutex] reports nothing.
//
// An entry for a class that has no built-in lock model is recursive unless it
// says "recursive": false, which [ConfiguredMutex] needs for
// [SelfDeadlock::relock_bad]. Starvation never counts a try-lock ("trylock" or
// "trylock_zero") as an acquisition. A deadlock between two methods is
// reported once, on the first of them.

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

class ConfiguredRecursiveMutex {
 public:
  void acquire();
  void release();
};

class UnmodelledMutex {
 public:
  void acquire();
  void release();
};

class OppositeOrder {
 public:
  void first_then_second_bad() {
    first_.acquire();
    second_.acquire();
    second_.release();
    first_.release();
  }

  void second_then_first_bad() {
    second_.acquire();
    first_.acquire();
    first_.release();
    second_.release();
  }

 private:
  ConfiguredMutex first_;
  ConfiguredMutex second_;
};

// a try-lock that fails does not wait, so it cannot close a cycle
class TryLockOrder {
 public:
  void first_then_try_second_ok() {
    first_.acquire();
    if (second_.try_acquire()) {
      second_.release();
    }
    first_.release();
  }

  void first_then_timed_second_ok() {
    first_.acquire();
    if (second_.timed_acquire(100) == 0) {
      second_.release();
    }
    first_.release();
  }

  void second_then_first_ok() {
    second_.acquire();
    first_.acquire();
    first_.release();
    second_.release();
  }

 private:
  ConfiguredMutex first_;
  ConfiguredMutex second_;
};

class SelfDeadlock {
 public:
  // needs "recursive": false in the entry for [ConfiguredMutex]
  void relock_bad() {
    mutex_.acquire();
    mutex_.acquire();
    mutex_.release();
    mutex_.release();
  }

  void relock_recursive_ok() {
    recursive_.acquire();
    recursive_.acquire();
    recursive_.release();
    recursive_.release();
  }

  void relock_unmodelled_ok() {
    unmodelled_.acquire();
    unmodelled_.acquire();
    unmodelled_.release();
    unmodelled_.release();
  }

 private:
  ConfiguredMutex mutex_;
  ConfiguredRecursiveMutex recursive_;
  UnmodelledMutex unmodelled_;
};

// the same lock orders as [OppositeOrder] on mutexes that have no lock model
class UnmodelledOppositeOrder {
 public:
  void first_then_second_ok() {
    first_.acquire();
    second_.acquire();
    second_.release();
    first_.release();
  }

  void second_then_first_ok() {
    second_.acquire();
    first_.acquire();
    first_.release();
    second_.release();
  }

 private:
  UnmodelledMutex first_;
  UnmodelledMutex second_;
};
} // namespace lock_model_config
