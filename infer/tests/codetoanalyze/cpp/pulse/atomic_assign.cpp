/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <atomic>
#include <thread>
#include <unistd.h>

// libc++ declares operator=(T) on std::atomic itself. Library headers are not
// translated in tests, so `a = v` used to be an unknown call that dropped v.
namespace atomic_assign {

struct Holder {
  std::atomic<int> fd_{-1};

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

void assign_load_impossible_npe_ok() {
  std::atomic<int> a(0);
  int* p = nullptr;
  a = 1;
  if (a.load() != 1) {
    *p = 42;
  }
}

void assign_load_possible_npe_bad() {
  std::atomic<int> a(0);
  int* p = nullptr;
  a = 1;
  if (a.load() == 1) {
    *p = 42;
  }
}

void assign_result_impossible_npe_ok() {
  std::atomic<int> a(0);
  int* p = nullptr;
  int r = (a = 3);
  if (r != 3) {
    *p = 42;
  }
}

void assign_result_possible_npe_bad() {
  std::atomic<int> a(0);
  int* p = nullptr;
  int r = (a = 3);
  if (r == 3) {
    *p = 42;
  }
}

void bool_assign_load_impossible_npe_ok() {
  std::atomic<bool> a(false);
  int* p = nullptr;
  a = true;
  if (!a.load()) {
    *p = 42;
  }
}

// The argument is converted to bool before it is stored and returned.
void bool_assign_result_normalised_bad() {
  std::atomic<bool> a(false);
  int* p = nullptr;
  if ((a = 2) == true) {
    *p = 42;
  }
}

void bool_assign_load_normalised_bad() {
  std::atomic<bool> a(false);
  int* p = nullptr;
  a = 2;
  if (a.load() == true) {
    *p = 42;
  }
}

void bool_assign_load_normalised_ok() {
  std::atomic<bool> a(false);
  int* p = nullptr;
  a = 2;
  if (a.load() != true) {
    *p = 42;
  }
}

// A narrowing conversion can change the value: 256 becomes 0.
void symbolic_narrow_bad(int input) {
  std::atomic<unsigned char> a(1);
  int* p = nullptr;
  unsigned char result = (a = input);
  if (input == 256 && result == 0) {
    *p = 42;
  }
}

void symbolic_unsigned_bad(long long input) {
  std::atomic<unsigned> a(1);
  int* p = nullptr;
  unsigned result = (a = input);
  if (input == 4294967296LL && result == 0) {
    *p = 42;
  }
}

void symbolic_narrow_load_is_result_ok(int input) {
  std::atomic<unsigned char> a(1);
  int* p = nullptr;
  unsigned char result = (a = input);
  if (a.load() != result) {
    *p = 42;
  }
}

void pointer_assign_null_bad() {
  int x = 0;
  std::atomic<int*> a(&x);
  a = nullptr;
  *a.load() = 1;
}

// A thread that may write the atomic makes the assigned value unknown again.
void assign_then_join_bad() {
  std::atomic<int> a(0);
  int* p = nullptr;
  a = 1;
  std::thread writer([&a] { a.store(2); });
  writer.join();
  if (a.load() == 2) {
    *p = 42;
  }
}

void assign_while_running_then_join_bad() {
  std::atomic<int> a(0);
  int* p = nullptr;
  std::thread writer([&a] { a.store(2); });
  a = 1;
  writer.join();
  if (a.load() == 2) {
    *p = 42;
  }
}

void assign_while_running_bad() {
  std::atomic<int> a(0);
  int* p = nullptr;
  std::thread writer([&a] { a.store(2); });
  a = 1;
  if (a.load() == 2) {
    *p = 42;
  }
  writer.join();
}

void assign_while_reader_running_ok() {
  std::atomic<int> a(0);
  int* p = nullptr;
  std::thread reader([&a] { (void)a.load(); });
  a = 1;
  if (a.load() != 1) {
    *p = 42;
  }
  reader.join();
}

// The atomic stays shared once a thread may have written it, even after join.
void FP_assign_after_join_ok() {
  std::atomic<int> a(0);
  int* p = nullptr;
  std::thread writer([&a] { a.store(2); });
  writer.join();
  a = 1;
  if (a.load() != 1) {
    *p = 42;
  }
}

} // namespace atomic_assign
