/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The RacerD issues of this file fit, and are reported.

namespace std {
class mutex {
 public:
  void lock();
  void unlock();
};
} // namespace std

class OneRace {
 public:
  void write() {
    mutex_.lock();
    count_ = 1;
    mutex_.unlock();
  }

  int read_bad() { return count_; }

 private:
  std::mutex mutex_;
  int count_;
};
