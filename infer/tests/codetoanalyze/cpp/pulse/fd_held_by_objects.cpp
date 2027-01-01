/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <fcntl.h>
#include <unistd.h>
#include <utility>
#include <vector>

namespace fd_held_by_objects {
struct ClosingFd {
  explicit ClosingFd(int fd) : fd_(fd) {}
  ~ClosingFd() {
    if (fd_ >= 0) {
      close(fd_);
    }
  }
  int fd_;
};

// keeps only whether the descriptor is valid
struct ValidFd {
  explicit ValidFd(const int& fd) : valid_(fd >= 0) {}
  ~ValidFd() {}
  bool valid_;
};

struct OpaqueValidFd {
  explicit OpaqueValidFd(const int& fd);
  ~OpaqueValidFd();
};

// takes the descriptor by value and has a destructor: taken to own it
struct OpaqueOwnerFd {
  explicit OpaqueOwnerFd(int fd);
  ~OpaqueOwnerFd();
};

using Pairs = std::vector<std::pair<int, int>>;

void emplace_into_pair_vector_ok(Pairs& v, const char* path) {
  int fd = open(path, O_RDONLY);
  v.emplace_back(fd, 0);
}

void emplace_into_opaque_owner_vector_ok(std::vector<OpaqueOwnerFd>& v,
                                         const char* path) {
  int fd = open(path, O_RDONLY);
  v.emplace_back(fd);
}

void swap_into_other_vector_ok(Pairs& v, Pairs& other, const char* path) {
  int fd = open(path, O_RDONLY);
  v.emplace_back(fd, 0);
  v.swap(other);
}

// std::vector::swap is not modelled: the analysis still sees the descriptor in
// the caller's vector after the swap. The element really ends up in the local
// vector, which is destroyed, so the descriptor leaks and nothing reports it.
void FN_swap_with_local_vector_bad(Pairs& v, const char* path) {
  Pairs local;
  int fd = open(path, O_RDONLY);
  v.emplace_back(fd, 0);
  v.swap(local);
}

// The same through the usual idiom to free a vector's memory: swap it with an
// empty temporary.
void FN_swap_with_empty_temporary_bad(Pairs& v, const char* path) {
  int fd = open(path, O_RDONLY);
  v.emplace_back(fd, 0);
  Pairs().swap(v);
}

// a bool keeps only whether the descriptor is non-zero
void emplace_into_bool_pair_vector_bad(std::vector<std::pair<bool, int>>& v,
                                       const char* path) {
  int fd = open(path, O_RDONLY);
  v.emplace_back(fd, 0);
}

void delete_heap_pair_bad(const char* path) {
  int fd = open(path, O_RDONLY);
  delete new std::pair<int, int>(fd, 0);
}

void emplace_into_wrapper_vector_ok(std::vector<ClosingFd>& v,
                                    const char* path) {
  int fd = open(path, O_RDONLY);
  v.emplace_back(fd);
}

void close_then_pop_back_ok(Pairs& v, const char* path) {
  int fd = open(path, O_RDONLY);
  v.emplace_back(fd, 0);
  close(v.back().first);
  v.pop_back();
}

void emplace_into_local_pair_vector_bad(const char* path) {
  Pairs v;
  int fd = open(path, O_RDONLY);
  v.emplace_back(fd, 0);
}

void emplace_then_pop_back_bad(Pairs& v, const char* path) {
  int fd = open(path, O_RDONLY);
  v.emplace_back(fd, 0);
  v.pop_back();
}

void push_temporary_then_pop_back_bad(Pairs& v, const char* path) {
  int fd = open(path, O_RDONLY);
  v.push_back({fd, 0});
  v.pop_back();
}

void emplace_into_validity_vector_bad(std::vector<ValidFd>& v,
                                      const char* path) {
  int fd = open(path, O_RDONLY);
  v.emplace_back(fd);
}

void emplace_into_opaque_validity_vector_bad(std::vector<OpaqueValidFd>& v,
                                             const char* path) {
  int fd = open(path, O_RDONLY);
  v.emplace_back(fd);
}

void emplace_field_into_validity_vector_bad(std::vector<ValidFd>& v,
                                            const char* path) {
  struct Saved {
    int fd;
  };
  Saved saved{open(path, O_RDONLY)};
  v.emplace_back(saved.fd);
}
} // namespace fd_held_by_objects
