/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <fcntl.h>
#include <sys/mman.h>
#include <sys/socket.h>
#include <unistd.h>

namespace fd_handed_over {
// POSIX functions without a model use a descriptor without taking it over, so a
// temporary handed to one of them leaks there
void mmap_temporary_bad(const char* path) {
  mmap(nullptr, 4096, PROT_READ, MAP_PRIVATE, open(path, O_RDONLY), 0);
}
void dup2_temporary_bad(const char* path) { dup2(open(path, O_RDWR), 0); }
void connect_temporary_socket_bad(const sockaddr* addr, socklen_t len) {
  connect(socket(AF_INET, SOCK_STREAM, 0), addr, len);
}
// a callee in a recursion cycle has no summary yet, but its code is analyzed:
// it does not adopt the temporary
void recursive_walk_bad(int dirfd, int depth) {
  if (depth > 0) {
    recursive_walk_bad(openat(dirfd, "x", O_RDONLY), depth - 1);
  }
}
} // namespace fd_handed_over
