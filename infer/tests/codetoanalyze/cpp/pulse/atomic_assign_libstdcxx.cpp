/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <unistd.h>

// Mirrors how libstdc++ lays out std::atomic: the integral specializations
// inherit operator=(T) from std::__atomic_base, while std::atomic<bool> keeps
// an std::__atomic_base in a member and forwards to it. Do not include C++
// standard headers: they pull in the real <atomic>.
namespace std {

template <typename _ITp>
struct __atomic_base {
  _ITp _M_i;

  _ITp operator=(_ITp __i) noexcept;
  void store(_ITp __i, int __m = 5) noexcept;
  _ITp load(int __m = 5) const noexcept;
  _ITp exchange(_ITp __i, int __m = 5) noexcept;
};

template <typename _Tp>
struct atomic;

template <>
struct atomic<int> : __atomic_base<int> {
  using __atomic_base<int>::operator=;
};

template <>
struct atomic<unsigned char> : __atomic_base<unsigned char> {
  using __atomic_base<unsigned char>::operator=;
};

template <>
struct atomic<bool> {
  __atomic_base<bool> _M_base;

  bool operator=(bool __i) noexcept { return _M_base.operator=(__i); }
  bool load(int __m = 5) const noexcept { return _M_base.load(__m); }
};

} // namespace std

namespace atomic_assign_libstdcxx {

struct Holder {
  std::atomic<int> fd_;

  void close_held() {
    int fd = fd_.exchange(-1);
    if (fd >= 0) {
      close(fd);
    }
  }

  void assign_then_close_ok(int src) {
    int fd = dup(src);
    if (fd < 0) {
      return;
    }
    fd_ = fd;
    close_held();
  }

  void store_then_close_ok(int src) {
    int fd = dup(src);
    if (fd < 0) {
      return;
    }
    fd_.store(fd);
    close_held();
  }

  void assign_overwritten_bad(int src) {
    int fd = dup(src);
    if (fd < 0) {
      return;
    }
    fd_ = fd;
    fd_ = -1;
    close_held();
  }

  void not_stored_bad(int src) {
    int fd = dup(src);
    if (fd < 0) {
      return;
    }
  }
};

// A narrowing conversion can change the value: 256 becomes 0.
void symbolic_narrow_bad(int input) {
  std::atomic<unsigned char> a;
  int* p = nullptr;
  unsigned char result = (a = input);
  if (input == 256 && result == 0) {
    *p = 42;
  }
}

// The value lives in the _M_base member, so operator= must not be modelled as a
// store to the std::atomic<bool> object itself, which load() does not read.
void bool_member_assign_load_ok() {
  std::atomic<bool> b;
  int* p = nullptr;
  b = true;
  if (!b.load()) {
    *p = 42;
  }
}

void bool_member_assign_load_bad() {
  std::atomic<bool> b;
  int* p = nullptr;
  b = true;
  if (b.load()) {
    *p = 42;
  }
}

} // namespace atomic_assign_libstdcxx
