/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The frontend splits a destructor into the destructor the program calls and
// an inner destructor holding the body. A report keeps the destructor's name
// when the destructor has the deadlock too; when it does not, the inner
// destructor's report is the only one, and it stays.

#include <mutex>

namespace destructor_witness {

std::mutex first_lock;
std::mutex second_lock;

// returns holding first_lock
struct KeepsFirst {
  virtual ~KeepsFirst() { first_lock.lock(); }
};

// The body takes first_lock then second_lock, and the virtual base destructor
// that the destructor runs after it returns holding first_lock: the
// destructor's own summary need not keep the pair of the body.
struct Drains : virtual KeepsFirst {
  ~Drains() {
    std::lock_guard<std::mutex> f(first_lock);
    std::lock_guard<std::mutex> s(second_lock);
  }

  void second_then_first_bad() {
    std::lock_guard<std::mutex> s(second_lock);
    std::lock_guard<std::mutex> f(first_lock);
  }
};

void drive(Drains* drains) {
  drains->second_then_first_bad();
  delete drains;
}

} // namespace destructor_witness
