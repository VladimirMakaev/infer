/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The layout of folly::small_vector. With inline storage, the top bit of the size word says whether
// the elements are on the heap, and a union holds either the heap pointer or the inline elements;
// data() reads the heap pointer only when that bit is set, but Pulse cannot always decide the bit
// test, and the default constructor stores null in the heap pointer. Without inline storage
// (MaxInline == 0) the elements are always on the heap. The suite's .inferconfig models Data::heap()
// as returning non-null with the existing pulse-model-return-nonnull-list option.
namespace folly {

template <class T, unsigned long MaxInline = 1, class Policy = void>
class small_vector {
 public:
  small_vector() : size_(0) {}

  // an inline vector holding [first, second], with a size of at most 2
  small_vector(T first, T second, unsigned long long size) : size_(0) {
    u.storage_[0] = first;
    u.storage_[1] = second;
    setSize(size & ~kExternMask);
  }

  small_vector(small_vector&& o) : size_(0) {
    if (o.isExtern()) {
      u.pdata_.heap_ = o.u.pdata_.heap_;
      size_ = o.size_;
      o.size_ = 0;
    } else {
      u.storage_[0] = o.u.storage_[0];
      u.storage_[1] = o.u.storage_[1];
      setSize(o.size());
    }
  }

  T* data() { return isExtern() ? u.heap() : u.buffer(); }

  unsigned long long size() const { return size_ & ~kExternMask; }

 private:
  static constexpr bool kAlwaysUseHeap = MaxInline == 0;
  static constexpr unsigned long long kExternMask = 1ULL << 63;

  bool isExtern() const { return kAlwaysUseHeap || (kExternMask & size_) != 0; }

  void setSize(unsigned long long size) { size_ = (kExternMask & size_) | size; }

  unsigned long long size_;
  union Data {
    explicit Data() { pdata_.heap_ = nullptr; }

    struct HeapPtr {
      T* heap_;
    } pdata_;
    T storage_[MaxInline == 0 ? 1 : MaxInline];

    T* buffer() { return storage_; }
    T* heap() { return pdata_.heap_; }
  } u;
};

} // namespace folly

namespace folly_small_vector {

unsigned long long unknown_size();

// without the configured model this is reported: the flag test after the move is not decided
int moved_inline_vector_data_ok() {
  folly::small_vector<int, 2> source(1, 2, 1ULL + (unknown_size() & 1ULL));
  folly::small_vector<int, 2> vector(static_cast<folly::small_vector<int, 2>&&>(source));
  return vector.data()[0];
}

int null_inline_element_bad() {
  int* p = nullptr;
  folly::small_vector<int*, 2> vector(p, p, 2);
  return *vector.data()[0];
}

// a vector without inline storage keeps its elements on the heap, and an empty one has a null
// data(); the configured model hides this real null dereference
int FN_heap_only_empty_data_bad() {
  folly::small_vector<int, 0> empty;
  return *empty.data();
}

} // namespace folly_small_vector
