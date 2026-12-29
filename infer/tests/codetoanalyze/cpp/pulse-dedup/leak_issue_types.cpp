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

static int range_with_flags(unsigned first, unsigned last, int flags) {
  return close_range(first, last, flags);
}

// the flags reach close_range through a parameter, and the caller only asks
// for close-on-exec: the descriptor stays open
void a6_cloexec_via_wrapper_leak_bad() {
  int fd = open("hi.txt", O_RDONLY);
  if (fd == -1) {
    return;
  }
  if (range_with_flags(fd, fd, 4) == -1) {
    close(fd);
  }
}

// Callers only get a view of the connection, its first member, and recover
// the connection from it to close it. The connection is not reported (the
// issue type is disabled), and the descriptor it holds must not be reported
// instead.
struct Conn {
  int refs;
  int fd;
};

static int* c1_open_conn_view() {
  int fd = open("hi.txt", O_RDONLY);
  if (fd == -1) {
    return nullptr;
  }
  Conn* c = new Conn();
  c->fd = fd;
  c->refs = 1;
  return &c->refs;
}

static void c1_close_conn_view(int* view) {
  Conn* c = reinterpret_cast<Conn*>(view);
  close(c->fd);
  delete c;
}

void c1_use_conn_ok() {
  int* view = c1_open_conn_view();
  if (view != nullptr) {
    c1_close_conn_view(view);
  }
}

static int* c1_attach_conn_view(int fd) {
  Conn* c = new Conn();
  c->fd = fd;
  c->refs = 1;
  return &c->refs;
}

// The caller drops the view of a connection holding its descriptor: the
// connection is not reported, the descriptor is.
void c1_attach_drop_conn_view_bad() {
  int fd = open("hi.txt", O_RDONLY);
  if (fd == -1) {
    return;
  }
  int* view = c1_attach_conn_view(fd);
  if (view == nullptr) {
    close(fd);
  }
}

// Same with malloc: the connection, reachable from the view of its first field,
// is not reported either.
struct MallocConn {
  int refs;
  int fd;
};

static int* b1_open_conn_view() {
  int fd = open("hi.txt", O_RDONLY);
  if (fd == -1) {
    return nullptr;
  }
  MallocConn* c = (MallocConn*)malloc(sizeof(MallocConn));
  if (c == nullptr) {
    close(fd);
    return nullptr;
  }
  c->fd = fd;
  c->refs = 1;
  return &c->refs;
}

static void b1_close_conn_view(int* view) {
  MallocConn* c = (MallocConn*)view;
  close(c->fd);
  free(c);
}

void b1_use_conn_ok() {
  int* view = b1_open_conn_view();
  if (view != nullptr) {
    b1_close_conn_view(view);
  }
}
