/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/select.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/syscall.h>
#include <sys/types.h>
#include <unistd.h>

// not declared by the headers above on every platform
int accept4(int sockfd, struct sockaddr* addr, socklen_t* addrlen, int flags);
int creat64(const char* path, mode_t mode);
int epoll_create(int size);
int epoll_create1(int flags);
int eventfd(unsigned int initval, int flags);
int inotify_init(void);
int inotify_init1(int flags);
int memfd_create(const char* name, unsigned int flags);
int mkostemp(char* tmpl, int flags);
int pipe2(int fds[2], int flags);
int timerfd_create(int clockid, int flags);

int* get_fds_slot(void* ctx);
int* get_global_fds(void);
void register_fd(int fd);
struct fd_wrapper* wrap_fd(int fd, int close_on_free);
void attach_fd_wrapper(void* owner, struct fd_wrapper* wrapper);

void fileNotClosed_bad() {
  int fd = open("hi.txt", O_WRONLY | O_CREAT | O_TRUNC, 0600);
  if (fd != -1) {
    char buffer[256];
    write(fd, buffer, strlen(buffer));
  }
}

void fileClosed_ok() {
  int fd = open("hi.txt", O_WRONLY | O_CREAT | O_TRUNC, 0600);
  if (fd != -1) {
    char buffer[256];
    write(fd, buffer, strlen(buffer));
    close(fd);
  }
}

FILE* handler;

void fdopen_to_global_ok() {
  int fd = open("hi.txt", O_WRONLY | O_CREAT | O_TRUNC, 0600);
  if (fd != -1) {
    handler = fdopen(fd, "w");
    if (handler) {
      fclose(handler);
    } else {
      close(fd);
    }
  }
}

void gzdopen_to_global_ok() {
  int fd = open("hi.txt", O_WRONLY | O_CREAT | O_TRUNC, 0600);
  if (fd != -1) {
    handler = gzdopen(fd, "w");
    if (handler) {
      fclose(handler);
    } else {
      close(fd);
    }
  }
}

int fdopen_failure_leaks_fd_bad() {
  int fd = open("hi.txt", O_RDONLY, 0);
  if (fd == -1) {
    return -1;
  }
  FILE* f = fdopen(fd, "r");
  if (!f) {
    return -1;
  }
  int c = fgetc(f);
  fclose(f);
  return c;
}

void fdopen_then_close_fd_bad() {
  int fd = open("hi.txt", O_RDONLY, 0);
  if (fd == -1) {
    return;
  }
  FILE* f = fdopen(fd, "r");
  close(fd);
  if (f) {
    fclose(f);
  }
}

void fdopen_unchecked_fclose_bad() {
  int fd = open("hi.txt", O_RDONLY, 0);
  if (fd == -1) {
    return;
  }
  FILE* f = fdopen(fd, "r");
  fclose(f);
}

void gzdopen_failure_leaks_fd_bad() {
  int fd = open("hi.txt", O_RDONLY, 0);
  if (fd == -1) {
    return;
  }
  handler = gzdopen(fd, "r");
  if (handler) {
    fclose(handler);
  }
}

void fdopen_minus_one_then_null_deref_bad() {
  FILE* f = fdopen(-1, "r");
  int* p = NULL;
  *p = 42;
}

int fdopendir_failure_leaks_fd_bad() {
  int fd = open(".", O_RDONLY, 0);
  if (fd == -1) {
    return -1;
  }
  DIR* d = fdopendir(fd);
  if (!d) {
    return -1;
  }
  closedir(d);
  return 0;
}

int fdopendir_ok() {
  int fd = open(".", O_RDONLY, 0);
  if (fd == -1) {
    return -1;
  }
  DIR* d = fdopendir(fd);
  if (!d) {
    close(fd);
    return -1;
  }
  closedir(d);
  return 0;
}

void socketNotClosed_bad() {
  int fd = socket(AF_LOCAL, SOCK_RAW, 0);
  if (fd != -1) {
    char buffer[256];
    write(fd, buffer, strlen(buffer));
  }
}

int socketClosed_ok() {
  int socketFD = socket(AF_LOCAL, SOCK_RAW, 0);
  if (socketFD == -1) {
    return -1;
  }

  int status;

  status = fcntl(socketFD, F_SETFL, O_NONBLOCK);
  if (status == -1) {
    close(socketFD);
    return -1;
  }

  int reuseaddr = 1;
  status = setsockopt(
      socketFD, SOL_SOCKET, SO_REUSEADDR, &reuseaddr, sizeof(reuseaddr));
  if (status == -1) {
    close(socketFD);
    return -1;
  }

  int nosigpipe = 1;
  status = setsockopt(
      socketFD, SOL_SOCKET, SO_REUSEADDR, &nosigpipe, sizeof(nosigpipe));
  if (status == -1) {
    close(socketFD);
    return -1;
  }

  return socketFD;
}

void openWithoutModeNotClosed_bad() {
  int fd = open("hi.txt", O_RDONLY);
  if (fd != -1) {
    char buffer[256];
    read(fd, buffer, sizeof(buffer));
  }
}

int openWithoutModeNotClosedOnError_bad(char* buffer) {
  int fd = open("hi.txt", O_RDONLY | O_CLOEXEC);
  if (fd < 0) {
    return -1;
  }
  if (read(fd, buffer, 4) != 4) {
    return -1;
  }
  close(fd);
  return 0;
}

int openWithoutModeClosed_ok() {
  int fd = open("hi.txt", O_RDONLY);
  if (fd < 0) {
    return -1;
  }
  close(fd);
  return 0;
}

int openWithoutModeReturned_ok() { return open("hi.txt", O_RDONLY); }

void openatNotClosed_bad(int dirFd) {
  int fd = openat(dirFd, "hi.txt", O_RDONLY);
  if (fd != -1) {
    char buffer[256];
    read(fd, buffer, sizeof(buffer));
  }
}

void openatWithModeNotClosed_bad() {
  int fd = openat(AT_FDCWD, "hi.txt", O_WRONLY | O_CREAT | O_TRUNC, 0600);
  if (fd != -1) {
    char buffer[256];
    write(fd, buffer, strlen(buffer));
  }
}

void openatClosed_ok(int dirFd) {
  int fd = openat(dirFd, "hi.txt", O_RDONLY);
  if (fd != -1) {
    close(fd);
  }
}

// glibc declares these only with _LARGEFILE64_SOURCE, macOS not at all
int open64(const char* path, int flags, ...);
int openat64(int dirFd, const char* path, int flags, ...);

void open64NotClosed_bad() {
  int fd = open64("hi.txt", O_RDONLY);
  if (fd != -1) {
    char buffer[256];
    read(fd, buffer, sizeof(buffer));
  }
}

void openat64NotClosed_bad(int dirFd) {
  int fd = openat64(dirFd, "hi.txt", O_RDONLY);
  if (fd != -1) {
    char buffer[256];
    read(fd, buffer, sizeof(buffer));
  }
}

// from Android's <android/fdsan.h>
int android_fdsan_close_with_tag(int fd, uint64_t expected_tag);

void fdsanClosed_ok() {
  int fd = open("hi.txt", O_WRONLY | O_CREAT | O_TRUNC, 0600);
  if (fd != -1) {
    android_fdsan_close_with_tag(fd, 0);
  }
}

int unknown_query_of_fd(int fd);

int returnUnknownQueryOfFd_bad() {
  int fd = open("hi.txt", O_RDONLY);
  if (fd == -1) {
    return -1;
  }
  return unknown_query_of_fd(fd);
}

int unknown_close_of_fd(int fd);

// FP: Pulse does not know that the unknown function closes [fd]
int FP_returnUnknownCloseOfFd_ok() {
  int fd = open("hi.txt", O_RDONLY);
  if (fd == -1) {
    return -1;
  }
  return unknown_close_of_fd(fd);
}

void creat_not_closed_bad() { int fd = creat("hi.txt", 0600); }

void creat64_not_closed_bad() { int fd = creat64("hi.txt", 0600); }

void dup_not_closed_bad(int fd) { int copy = dup(fd); }

void dup_closed_ok(int fd) {
  int copy = dup(fd);
  if (copy != -1) {
    close(copy);
  }
}

void dup_does_not_close_argument_ok() {
  int fd = open("hi.txt", O_RDONLY, 0);
  if (fd == -1) {
    return;
  }
  int copy = dup(fd);
  if (copy != -1) {
    close(copy);
  }
  close(fd);
}

// fcntl's F_DUPFD duplicates a descriptor as dup() does
void fcntl_dupfd_not_closed_bad(int fd) { int copy = fcntl(fd, F_DUPFD, 0); }

int fcntl_dupfd_returned_ok(int fd) { return fcntl(fd, F_DUPFD, 3); }

int fcntl_dupfd_closed_on_all_paths_ok(int fd) {
  int copy = fcntl(fd, F_DUPFD, 3);
  if (copy == -1) {
    return -1;
  }
  if (fcntl(copy, F_SETFL, O_NONBLOCK) == -1) {
    close(copy);
    return -1;
  }
  close(copy);
  return 0;
}

int fcntl_dupfd_not_closed_on_error_bad(int fd) {
  int copy = fcntl(fd, F_DUPFD, 3);
  if (copy == -1) {
    return -1;
  }
  if (fcntl(copy, F_SETFL, O_NONBLOCK) == -1) {
    return -1;
  }
  close(copy);
  return 0;
}

// the number of F_DUPFD_CLOEXEC depends on the system the file is compiled
// for, which Pulse does not know, so its result is not tracked
void FN_fcntl_dupfd_cloexec_not_closed_bad(int fd) {
  int copy = fcntl(fd, F_DUPFD_CLOEXEC, 3);
}

// the other commands return no descriptor
void fcntl_setfd_result_not_closed_ok(int fd) {
  int ret = fcntl(fd, F_SETFD, FD_CLOEXEC);
}

// 67 is F_DUPFD_CLOEXEC in Darwin's C library but no command in Linux's,
// which this file is analysed with: the call fails
void fcntl_darwin_dupfd_cloexec_number_ok(int fd) {
  int copy = fcntl(fd, 67, 0);
}

// a negative descriptor or minimum, or a minimum above every descriptor,
// makes the call fail
void fcntl_dupfd_negative_minimum_ok(int fd) {
  int copy = fcntl(fd, F_DUPFD, -1);
}

void fcntl_dupfd_negative_descriptor_ok(void) {
  int copy = fcntl(-1, F_DUPFD, 0);
}

void fcntl_dupfd_maximum_minimum_ok(int fd) {
  int copy = fcntl(fd, F_DUPFD, INT_MAX);
}

// the call can only have failed where the caller then finds the descriptor or
// the minimum negative, or the result below the minimum
void fcntl_dupfd_minimum_checked_after_ok(int minimum) {
  int copy = fcntl(STDOUT_FILENO, F_DUPFD, minimum);
  if (minimum < 0) {
    return;
  }
  if (copy != -1) {
    close(copy);
  }
}

void fcntl_dupfd_descriptor_checked_after_ok(int fd) {
  int copy = fcntl(fd, F_DUPFD, 3);
  if (fd < 0) {
    return;
  }
  if (copy != -1) {
    close(copy);
  }
}

void fcntl_dupfd_compared_to_minimum_ok(int minimum) {
  if (minimum < 0) {
    return;
  }
  int copy = fcntl(STDOUT_FILENO, F_DUPFD, minimum);
  if (copy >= minimum) {
    close(copy);
  }
}

void fcntl_dupfd_unknown_minimum_not_closed_bad(int fd, int minimum) {
  int copy = fcntl(fd, F_DUPFD, minimum);
}

// the same through a helper that returns the copy
static int fcntl_dupfd_at_least_three(int fd) { return fcntl(fd, F_DUPFD, 3); }

void fcntl_dupfd_helper_result_checked_ok(int fd) {
  int copy = fcntl_dupfd_at_least_three(fd);
  if (copy < 0) {
    return;
  }
  close(copy);
}

void fcntl_dupfd_helper_result_not_closed_bad(int fd) {
  int copy = fcntl_dupfd_at_least_three(fd);
}

// with a minimum of 0, the result can be descriptor 0, e.g. once standard
// input is closed; kept as standard input, it is not leaked
int fcntl_dupfd_returns_zero_bad(void) {
  close(STDIN_FILENO);
  int copy = fcntl(STDERR_FILENO, F_DUPFD, 0);
  if (copy == STDIN_FILENO) {
    int* p = NULL;
    *p = 42;
  }
  return copy;
}

int fcntl_dupfd_cloexec_returns_zero_bad(void) {
  close(STDIN_FILENO);
  int copy = fcntl(STDERR_FILENO, F_DUPFD_CLOEXEC, 0);
  if (copy == STDIN_FILENO) {
    int* p = NULL;
    *p = 42;
  }
  return copy;
}

void fcntl_dupfd_minimum_zero_closed_ok(int fd) {
  int copy = fcntl(fd, F_DUPFD, 0);
  if (copy != -1) {
    close(copy);
  }
}

void fcntl_dupfd_zero_kept_ok(void) {
  close(STDIN_FILENO);
  int copy = fcntl(STDOUT_FILENO, F_DUPFD, 0);
  if (copy > 0) {
    close(copy);
  }
}

void fcntl_dupfd_closed_only_when_zero_bad(void) {
  int copy = fcntl(STDOUT_FILENO, F_DUPFD, 3);
  if (copy == 0) {
    close(copy);
  }
}

// the results are not split into outcomes before the caller tests them, so a
// test of many calls keeps every combination
void fcntl_dupfd_five_failures_bad(
    int fd0, int fd1, int fd2, int fd3, int fd4) {
  int copy0 = fcntl(fd0, F_DUPFD, 3);
  int copy1 = fcntl(fd1, F_DUPFD, 3);
  int copy2 = fcntl(fd2, F_DUPFD, 3);
  int copy3 = fcntl(fd3, F_DUPFD, 3);
  int copy4 = fcntl(fd4, F_DUPFD, 3);
  if (copy0 == -1 && copy1 == -1 && copy2 == -1 && copy3 == -1 && copy4 == -1) {
    int* p = NULL;
    *p = 42;
  }
  if (copy0 >= 0) {
    close(copy0);
  }
  if (copy1 >= 0) {
    close(copy1);
  }
  if (copy2 >= 0) {
    close(copy2);
  }
  if (copy3 >= 0) {
    close(copy3);
  }
  if (copy4 >= 0) {
    close(copy4);
  }
}

// Two duplicates are two descriptors, unlike two reads of the same flags
// (fcntl_twice_equal_ok): when both calls succeed the two can differ, and
// closing both is no double close, for fcntl() as for dup()
void dup_two_successes_can_differ_bad(int fd) {
  int first = dup(fd);
  if (first == -1) {
    return;
  }
  int second = dup(fd);
  if (second == -1) {
    close(first);
    return;
  }
  close(first);
  close(second);
  if (first != second) {
    int* p = NULL;
    *p = 42;
  }
}

void fcntl_dupfd_two_successes_can_differ_bad(int fd) {
  int first = fcntl(fd, F_DUPFD, 3);
  if (first == -1) {
    return;
  }
  int second = fcntl(fd, F_DUPFD, 3);
  if (second == -1) {
    close(first);
    return;
  }
  close(first);
  close(second);
  if (first != second) {
    int* p = NULL;
    *p = 42;
  }
}

void epoll_create_not_closed_bad() { int fd = epoll_create(1); }

void epoll_create1_not_closed_bad() { int fd = epoll_create1(0); }

void eventfd_not_closed_bad() { int fd = eventfd(0, 0); }

int eventfd_returned_ok() { return eventfd(0, 0); }

// Pulse does not know that an unknown function can take ownership of a
// descriptor passed by value
void FP_eventfd_passed_to_unknown_ok() {
  int fd = eventfd(0, 0);
  if (fd != -1) {
    register_fd(fd);
  }
}

void eventfd_closed_by_syscall_ok() {
  int fd = eventfd(0, 0);
  if (fd != -1) {
    syscall(SYS_close, fd);
  }
}

static int close_with_syscall(int fd) { return syscall(SYS_close, fd); }

void open_closed_by_syscall_in_callee_ok() {
  int fd = open("hi.txt", O_RDONLY);
  if (fd != -1) {
    close_with_syscall(fd);
  }
}

void close_after_syscall_close_bad() {
  int fd = open("hi.txt", O_RDONLY);
  if (fd != -1) {
    syscall(SYS_close, fd);
    close(fd);
  }
}

void eventfd_not_closed_by_other_syscall_bad() {
  int fd = eventfd(0, 0);
  if (fd != -1) {
    syscall(SYS_fsync, fd);
  }
}

void inotify_init_not_closed_bad() { int fd = inotify_init(); }

void inotify_init1_not_closed_bad() { int fd = inotify_init1(0); }

void timerfd_create_not_closed_bad() { int fd = timerfd_create(1, 0); }

void memfd_create_not_closed_bad() { int fd = memfd_create("buffer", 0); }

void mkstemp_not_closed_bad() {
  char name[] = "/tmp/fileXXXXXX";
  int fd = mkstemp(name);
}

void mkostemp_not_closed_bad() {
  char name[] = "/tmp/fileXXXXXX";
  int fd = mkostemp(name, 0);
}

int accept_not_closed_bad(int listen_fd) {
  int fd = accept(listen_fd, NULL, NULL);
  if (fd == -1) {
    return -1;
  }
  return 0;
}

int accept4_not_closed_bad(int listen_fd) {
  int fd = accept4(listen_fd, NULL, NULL, 0);
  if (fd == -1) {
    return -1;
  }
  return 0;
}

int accept_writes_address_ok(int listen_fd) {
  struct sockaddr addr;
  socklen_t len = sizeof(addr);
  int fd = accept(listen_fd, &addr, &len);
  if (fd == -1) {
    return -1;
  }
  close(fd);
  return addr.sa_family;
}

void accept_twice_ok(int listen_fd) {
  int fd1 = accept(listen_fd, NULL, NULL);
  int fd2 = accept(listen_fd, NULL, NULL);
  if (fd1 != -1) {
    close(fd1);
  }
  if (fd2 != -1) {
    close(fd2);
  }
}

struct listener {
  int fd;
  void* (*on_accept)(int fd, void* context);
  void* context;
};

void* accept_passed_to_callback_ok(struct listener* l) {
  int fd = accept(l->fd, NULL, NULL);
  if (fd == -1) {
    return NULL;
  }
  return l->on_accept(fd, l->context);
}

void accept_wrapped_by_unknown_ok(int listen_fd, void* owner) {
  int fd = accept(listen_fd, NULL, NULL);
  if (fd != -1) {
    attach_fd_wrapper(owner, wrap_fd(fd, 1));
  }
}

void* mmap_failure_not_closed_bad(const char* path, size_t size) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return NULL;
  }
  void* p = mmap(NULL, size, PROT_READ, MAP_PRIVATE, fd, 0);
  if (p == MAP_FAILED) {
    return NULL;
  }
  close(fd);
  return p;
}

int pipe_not_closed_bad() {
  int fds[2];
  if (pipe(fds) == -1) {
    return -1;
  }
  return 0;
}

int pipe_one_end_closed_bad() {
  int fds[2];
  if (pipe(fds) == -1) {
    return -1;
  }
  close(fds[0]);
  return 0;
}

int pipe_closed_ok() {
  int fds[2];
  if (pipe(fds) == -1) {
    return -1;
  }
  close(fds[0]);
  close(fds[1]);
  return 0;
}

// Pulse does not identify `(&fds[0])[i]`, where the model stores the
// descriptors, with `fds[i]`
int FP_pipe_address_of_first_element_ok() {
  int fds[2];
  if (pipe(&fds[0]) == -1) {
    return -1;
  }
  close(fds[0]);
  close(fds[1]);
  return 0;
}

int pipe_pointer_offset_ok(int* fds, int i) { return pipe(fds + 2 * i); }

// Pulse does not relate `slot` to the memory of `fds`, so the descriptors are
// unreachable as soon as they are created
int FP_pipe_pointer_offset_in_variable_ok(int* fds, int i) {
  int* slot = fds + 2 * i;
  return pipe(slot);
}

int pipe_unknown_destination_ok(void* ctx) { return pipe(get_fds_slot(ctx)); }

// Pulse only remembers that a pointer was returned by an unknown function when
// the call has arguments
int FP_pipe_unknown_destination_without_arguments_ok() {
  return pipe(get_global_fds());
}

int pipe2_not_closed_bad() {
  int fds[2];
  if (pipe2(fds, 0) == -1) {
    return -1;
  }
  close(fds[1]);
  return 0;
}

int socketpair_not_closed_bad() {
  int fds[2];
  if (socketpair(AF_UNIX, SOCK_STREAM, 0, fds) == -1) {
    return -1;
  }
  return 0;
}

void socketpair_one_end_returned_ok(int* out) {
  int fds[2];
  if (socketpair(AF_UNIX, SOCK_STREAM, 0, fds) == 0) {
    close(fds[0]);
    *out = fds[1];
  }
}

int popen_not_closed_bad(const char* command) {
  char buf[64];
  FILE* p = popen(command, "r");
  if (!p) {
    return -1;
  }
  if (!fgets(buf, sizeof(buf), p)) {
    return -1;
  }
  return pclose(p);
}

int popen_closed_ok(const char* command) {
  char buf[64];
  FILE* p = popen(command, "r");
  if (!p) {
    return -1;
  }
  fgets(buf, sizeof(buf), p);
  return pclose(p);
}

int popen_unchecked_bad(const char* command) {
  FILE* p = popen(command, "r");
  int c = fgetc(p);
  pclose(p);
  return c;
}

void pclose_twice_bad(const char* command) {
  FILE* p = popen(command, "r");
  if (p) {
    pclose(p);
    pclose(p);
  }
}

void tmpfile_not_closed_bad() { FILE* f = tmpfile(); }

void register_object(void* obj);

struct fd_holder {
  int fd;
};

void store_fd_and_register(struct fd_holder* h, int fd) {
  h->fd = fd;
  register_object(h);
}

void store_fd_in_object_then_register_in_callee_ok(struct fd_holder* h) {
  int fd = open("hi.txt", O_RDONLY);
  if (fd == -1) {
    return;
  }
  store_fd_and_register(h, fd);
}

void store_fd_and_register_indirect(struct fd_holder* h, int fd) {
  store_fd_and_register(h, fd);
}

void store_fd_then_register_in_nested_callee_ok(struct fd_holder* h) {
  int fd = open("hi.txt", O_RDONLY);
  if (fd == -1) {
    return;
  }
  store_fd_and_register_indirect(h, fd);
}

struct fd_holder_holder {
  struct fd_holder* inner;
};

void store_fd_in_inner_and_register(struct fd_holder_holder* h, int fd) {
  h->inner->fd = fd;
  register_object(h);
}

void store_fd_in_inner_object_then_register_in_callee_ok(
    struct fd_holder_holder* h) {
  int fd = open("hi.txt", O_RDONLY);
  if (fd == -1) {
    return;
  }
  store_fd_in_inner_and_register(h, fd);
}

int read_fd_and_register(struct fd_holder* h) {
  int fd = h->fd;
  register_object(h);
  return fd;
}

void store_fd_then_callee_reads_and_registers_ok() {
  struct fd_holder local;
  int fd = open("hi.txt", O_RDONLY);
  if (fd == -1) {
    return;
  }
  local.fd = fd;
  read_fd_and_register(&local);
}

void store_fd_and_register_other(struct fd_holder* h,
                                 struct fd_holder* other,
                                 int fd) {
  h->fd = fd;
  register_object(other);
}

void callee_registers_other_object_leak_bad(struct fd_holder* other) {
  struct fd_holder local;
  int fd = open("hi.txt", O_RDONLY);
  if (fd == -1) {
    return;
  }
  store_fd_and_register_other(&local, other, fd);
}

void close_twice_after_register_in_callee_bad(struct fd_holder* h) {
  int fd = open("hi.txt", O_RDONLY);
  if (fd == -1) {
    return;
  }
  store_fd_and_register(h, fd);
  close(fd);
  close(fd);
}

int read_after_close_after_register_in_callee_bad(struct fd_holder* h) {
  char buf[4];
  int fd = open("hi.txt", O_RDONLY);
  if (fd == -1) {
    return -1;
  }
  store_fd_and_register(h, fd);
  close(fd);
  return read(fd, buf, sizeof(buf));
}
