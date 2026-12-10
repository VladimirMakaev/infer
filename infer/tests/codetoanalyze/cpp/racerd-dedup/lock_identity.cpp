/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>

namespace lock_identity {

// the read and the write hold different mutexes
class DifferentMutexes {
  std::mutex read_mutex_, write_mutex_;
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(write_mutex_);
    value_ = v;
  }
  int read_bad() {
    std::lock_guard<std::mutex> lock(read_mutex_);
    return value_;
  }
};

// an unprotected read and a read under another mutex at one call site: the
// report of the unprotected read is kept as it is
class MixedCallSite {
  std::mutex common_, other_;
  int unprotected_ = 0;
  int other_mutex_ = 0;

  int read_both() {
    int result = unprotected_;
    std::lock_guard<std::mutex> lock(other_);
    return result + other_mutex_;
  }

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(common_);
    unprotected_ = v;
    other_mutex_ = v;
  }
  int read_bad() { return read_both(); }
};

} // namespace lock_identity
