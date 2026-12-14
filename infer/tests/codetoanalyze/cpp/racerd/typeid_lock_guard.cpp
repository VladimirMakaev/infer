/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <exception>
#include <mutex>
#include <typeinfo>

namespace typeid_lock_guard {

struct Polymorphic {
  virtual ~Polymorphic() = default;
};

// Leaving the try body releases the lock, also when typeid throws: the writes after the try are
// not protected by it, and the read races with them.
class TryBodyGuard {
 public:
  void write_after_try(Polymorphic* object) {
    try {
      std::lock_guard<std::mutex> guard(mutex_);
      (void)typeid(*object);
    } catch (const std::exception&) {
    }
    value_ = 2;
  }

  void write_after_returning_handler(bool flag) {
    Polymorphic* object = nullptr;
    if (flag) {
      object = &other_;
    }
    try {
      std::lock_guard<std::mutex> guard(mutex_);
      (void)typeid(*object);
    } catch (const std::exception&) {
      return;
    }
    value_ = 3;
  }

  void locked_write() {
    std::lock_guard<std::mutex> guard(mutex_);
    value_ = 1;
  }

  int read_value_bad() { return value_; }

 private:
  std::mutex mutex_;
  int value_ = 0;
  Polymorphic other_;
};

} // namespace typeid_lock_guard
