/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace flagged_size_union {

// A small vector whose size word also holds an "on the heap" flag, and whose storage is either a
// heap pointer or an inline buffer, read according to the flag.
class FlaggedVector {
 public:
  static constexpr unsigned long long kHeapFlag = 1ULL << 63;

  FlaggedVector() : size_(0) { storage_.heap = nullptr; }

  // an inline vector holding [first, second], with any size that fits next to the flag
  FlaggedVector(int first, int second, unsigned long long size) : FlaggedVector() {
    storage_.buffer[0] = first;
    storage_.buffer[1] = second;
    set_size(size & ~kHeapFlag);
  }

  FlaggedVector(FlaggedVector&& other) : size_(0) {
    storage_.heap = nullptr;
    if (other.on_heap()) {
      storage_.heap = other.storage_.heap;
      size_ = other.size_;
      other.size_ = 0;
    } else {
      storage_.buffer[0] = other.storage_.buffer[0];
      storage_.buffer[1] = other.storage_.buffer[1];
      set_size(other.size());
    }
  }

  int* data() { return on_heap() ? storage_.heap : storage_.buffer; }

  unsigned long long size() const { return size_ & ~kHeapFlag; }

  void set_raw_size(unsigned long long size) { size_ = size; }

 private:
  bool on_heap() const { return (kHeapFlag & size_) != 0; }

  void set_size(unsigned long long size) { size_ = (size_ & kHeapFlag) | size; }

  unsigned long long size_;
  union Storage {
    int* heap;
    int buffer[2];
    Storage() {}
  } storage_;
};

unsigned long long unknown_size();

// the inline branch of the move keeps only the size bits, so the flag stays clear and data() is the
// inline buffer
int moved_inline_vector_data_ok() {
  FlaggedVector source(1, 2, unknown_size());
  FlaggedVector vector(static_cast<FlaggedVector&&>(source));
  return vector.data()[0];
}

int cleared_flag_data_ok() {
  FlaggedVector vector(1, 2, 0);
  vector.set_raw_size(unknown_size() & ~FlaggedVector::kHeapFlag);
  return vector.data()[0];
}

int kept_flag_data_bad() {
  FlaggedVector vector;
  vector.set_raw_size(unknown_size() & FlaggedVector::kHeapFlag);
  return vector.data()[0];
}

int unknown_raw_size_data_bad() {
  FlaggedVector vector;
  vector.set_raw_size(unknown_size());
  return vector.data()[0];
}

int flag_without_heap_data_bad() {
  FlaggedVector vector;
  vector.set_raw_size(FlaggedVector::kHeapFlag | 1);
  return vector.data()[0];
}

} // namespace flagged_size_union
