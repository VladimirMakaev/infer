/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Mirrors how libc++ keeps the bucket array of its hash tables: in a unique_ptr
// whose deleter also stores the number of buckets, which is zero while the
// array is null. __detach indexes the array only in its loop up to
// bucket_count(); the bucket accessors index it with the caller's number. Do
// not include C++ standard headers.
namespace std {
inline namespace __1 {

template <class _Tp, class _Dp>
class unique_ptr;

template <class _Tp, class _Dp>
class unique_ptr<_Tp[], _Dp> {
 public:
  unique_ptr() noexcept : __ptr_(), __deleter_() {}
  _Tp& operator[](unsigned long __i) const;
  void reset(_Tp* __p) noexcept;
  _Dp& get_deleter() noexcept;
  const _Dp& get_deleter() const noexcept;

 private:
  _Tp* __ptr_;
  _Dp __deleter_;
};

template <class _Alloc>
class __bucket_list_deallocator {
  unsigned long __size_;

 public:
  __bucket_list_deallocator() noexcept : __size_(0) {}
  unsigned long& size() noexcept { return __size_; }
  unsigned long size() const noexcept { return __size_; }
  void operator()(void** __p) noexcept;
};

template <class _Tp>
class allocator {};

template <class _Tp>
class __hash_table {
  unique_ptr<void*[], __bucket_list_deallocator<allocator<void*>>>
      __bucket_list_;

 public:
  __hash_table() noexcept {}
  unsigned long bucket_count() const noexcept {
    return __bucket_list_.get_deleter().size();
  }
  void rehash(unsigned long __n) {
    __bucket_list_.reset(new void*[__n]);
    __bucket_list_.get_deleter().size() = __n;
  }
  void* begin(unsigned long __n) const { return __bucket_list_[__n]; }
  void __detach() noexcept {
    unsigned long __bc = bucket_count();
    for (unsigned long __i = 0; __i != __bc; ++__i) {
      __bucket_list_[__i] = nullptr;
    }
  }
  void assign(const __hash_table& __u) {
    if (bucket_count() != 0) {
      __detach();
    }
  }
};

} // namespace __1
} // namespace std

namespace hash_table_buckets_libcxx {

using Table = std::__hash_table<int>;

// Assigning to a default table detaches its nodes, and the loop in __detach
// does not index the null bucket array.
void assign_to_default_table_ok(const Table& other) {
  Table table;
  table.assign(other);
}

// The path of the empty table goes on after the assignment.
int assign_to_default_table_then_null_bad(const Table& other) {
  Table table;
  table.assign(other);
  int* p = nullptr;
  return *p;
}

// A bucket accessor indexes the array with the caller's number.
void* first_bucket_of_default_table_bad() {
  Table table;
  return table.begin(0);
}

// After rehash the array is allocated: the detach loop and the accessor index
// it, and the path goes on.
int rehashed_table_then_null_bad(const Table& other) {
  Table table;
  table.rehash(2);
  table.assign(other);
  table.begin(0);
  int* p = nullptr;
  return *p;
}

// The analysis does not know that a default table has no buckets, and only the
// loop in __detach tells it that the array is allocated, not this check by the
// caller.
void* FP_first_bucket_of_counted_default_table_ok() {
  Table table;
  if (table.bucket_count() != 0) {
    return table.begin(0);
  }
  return nullptr;
}

} // namespace hash_table_buckets_libcxx
