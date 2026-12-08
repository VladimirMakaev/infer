/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>

namespace address_of {

int read_through(const int* p) { return *p; }

struct Part {
  int mode;
  int count;
};

// an address that is only compared yields a boolean: nothing is read through
// it
class Compared {
 public:
  void set(int v) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = v;
    part_.mode = v;
    buffer_[0] = v;
    current_ = &part_;
  }

  bool is_value_ok(const int* p) { return p == &value_; }

  bool is_mode_ok(const int* p) { return &part_.mode != p; }

  bool in_buffer_ok(const int* p) {
    return p >= &buffer_[0] && p < &buffer_[4];
  }

  bool not_null_ok() { return &part_.mode != nullptr; }

  // computing the address loads current_
  bool is_current_mode_bad(const int* p) { return &current_->mode == p; }

  // the comparison does not hide a read of the same field
  int compare_and_read_bad(const int* p) {
    if (p == &value_) {
      return 0;
    }
    return value_;
  }

  // nor the same address passed on
  bool compare_and_pass_bad(const int* p) {
    return p == &value_ || read_through(&value_) > 0;
  }

  // bound to a local, the address is read through
  int local_read_bad() {
    int* p = &value_;
    return *p;
  }

  int call_read_bad() { return read_through(&value_); }

 private:
  std::mutex mutex_;
  int value_;
  Part part_;
  int buffer_[4];
  Part* current_;
};

// an address that is stored, passed or returned may be read through later, by
// a callee or another method, and the read at the address stands for that
class Escaping {
 public:
  void set(int v) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = v;
    part_.mode = v;
  }

  // FP: nothing reads through saved_ here, but another method could
  void FP_save_ok() { saved_ = &part_.mode; }

  // FP: keep only stores the address
  void FP_pass_and_save_ok() { keep(&value_); }

  // FP: the caller may read through the returned address
  int* FP_return_address_ok() { return &value_; }

  int save_then_read_bad() {
    saved_ = &value_;
    return read_saved();
  }

  int save_then_callback_bad() {
    saved_ = &value_;
    int (*volatile callback)(int**) = &read_slot;
    return callback(&saved_);
  }

 private:
  void keep(int* p) { saved_ = p; }

  int read_saved() { return *saved_; }

  static int read_slot(int** slot) { return **slot; }

  std::mutex mutex_;
  int value_;
  Part part_;
  int* saved_;
};

} // namespace address_of
