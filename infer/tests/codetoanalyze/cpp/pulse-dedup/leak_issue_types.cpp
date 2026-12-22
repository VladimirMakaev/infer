/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <cstdlib>
#include <fcntl.h>
#include <unistd.h>

// MEMORY_LEAK_CPP is disabled by default: an object that leaks together with
// what it holds must not hide the leak of what it holds.

struct DescriptorHolder {
  int fd;
};

void new_holder_and_fd_leak_bad() {
  int fd = open("hi.txt", O_RDONLY);
  if (fd == -1) {
    return;
  }
  DescriptorHolder* h = new DescriptorHolder();
  h->fd = fd;
}

// only the object leaks: nothing to report with the default issue types
void new_holder_leaks_alone_ok() {
  int fd = open("hi.txt", O_RDONLY);
  if (fd == -1) {
    return;
  }
  DescriptorHolder* h = new DescriptorHolder();
  h->fd = fd;
  close(h->fd);
}

struct BufferHolder {
  char* buf;
};

void new_holder_and_malloc_buffer_leak_bad() {
  char* buf = (char*)malloc(16);
  if (buf == nullptr) {
    return;
  }
  BufferHolder* h = new BufferHolder();
  h->buf = buf;
}

// the descriptor, opened last, is reported first anyway
void fd_opened_after_new_holder_leak_bad() {
  DescriptorHolder* h = new DescriptorHolder();
  h->fd = open("hi.txt", O_RDONLY);
}

// two enabled leaks: one is reported, the memory allocated last
void independent_fd_and_malloc_leaks_bad() {
  int fd = open("hi.txt", O_RDONLY);
  if (fd == -1) {
    return;
  }
  BufferHolder* b = (BufferHolder*)malloc(sizeof(BufferHolder));
  if (b == nullptr) {
    close(fd);
    return;
  }
  b->buf = nullptr;
}

// closing a range of one descriptor closes it on success
void fd_closed_by_range_ok() {
  int fd = open("hi.txt", O_RDONLY);
  if (fd == -1) {
    return;
  }
  if (close_range(fd, fd, 0) == -1) {
    close(fd);
  }
}

// only the object leaks: the descriptor it holds is closed
void closed_by_range_ok() {
  int fd = open("hi.txt", O_RDONLY);
  if (fd == -1) {
    return;
  }
  DescriptorHolder* h = new DescriptorHolder();
  h->fd = fd;
  if (close_range(h->fd, h->fd, 0) == -1) {
    close(fd);
  }
}

// CLOSE_RANGE_CLOEXEC (4) only marks the descriptor close-on-exec
void range_marked_close_on_exec_leak_bad() {
  int fd = open("hi.txt", O_RDONLY);
  if (fd == -1) {
    return;
  }
  close_range(fd, fd, 4);
}

// the descriptors of a longer range are not known, so none is closed
void FP_closed_by_longer_range_ok() {
  int fd = open("hi.txt", O_RDONLY);
  if (fd == -1) {
    return;
  }
  if (close_range(fd, fd + 1, 0) == -1) {
    close(fd);
  }
}
