/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <fcntl.h>
#include <stdio.h>
#include <sys/ioctl.h>
#include <sys/stat.h>
#include <sys/syscall.h>
#include <unistd.h>

int read_after_close_bad() {
  int fd = open("hi.txt", O_RDONLY, 0);
  if (fd == -1) {
    return -1;
  }
  close(fd);
  char buf[4];
  return read(fd, buf, sizeof(buf));
}

int write_after_close_bad() {
  int fd = open("hi.txt", O_WRONLY, 0);
  if (fd == -1) {
    return -1;
  }
  close(fd);
  char buf[4] = {0};
  return write(fd, buf, sizeof(buf));
}

int ioctl_after_close_bad() {
  int fd = open("hi.txt", O_RDWR, 0);
  if (fd == -1) {
    return -1;
  }
  close(fd);
  return ioctl(fd, 42, 0);
}

int fstat_after_close_bad() {
  int fd = open("hi.txt", O_RDONLY, 0);
  if (fd == -1) {
    return -1;
  }
  close(fd);
  struct stat st;
  return fstat(fd, &st);
}

int dup_after_close_bad() {
  int fd = open("hi.txt", O_RDONLY, 0);
  if (fd == -1) {
    return -1;
  }
  close(fd);
  return dup(fd);
}

int fcntl_dupfd_after_close_bad() {
  int fd = open("hi.txt", O_RDONLY, 0);
  if (fd == -1) {
    return -1;
  }
  close(fd);
  return fcntl(fd, F_DUPFD_CLOEXEC, 3);
}

int read_after_close_long_fd_bad() {
  long fd = open("hi.txt", O_RDONLY, 0);
  if (fd == -1) {
    return -1;
  }
  close(fd);
  char buf[4];
  return read(fd, buf, sizeof(buf));
}

void double_close_bad() {
  int fd = open("hi.txt", O_RDONLY, 0);
  if (fd == -1) {
    return;
  }
  close(fd);
  close(fd);
}

int read_after_syscall_close_bad() {
  int fd = open("hi.txt", O_RDONLY, 0);
  if (fd == -1) {
    return -1;
  }
  syscall(SYS_close, fd);
  char buf[4];
  return read(fd, buf, sizeof(buf));
}

void close_fd(int fd) { close(fd); }

int read_after_close_in_callee_bad() {
  int fd = open("hi.txt", O_RDONLY, 0);
  if (fd == -1) {
    return -1;
  }
  close_fd(fd);
  char buf[4];
  return read(fd, buf, sizeof(buf));
}

int read_fd(int fd) {
  char buf[4];
  return read(fd, buf, sizeof(buf));
}

int read_fd_indirect(int fd) { return read_fd(fd); }

int read_in_callee_after_close_bad() {
  int fd = open("hi.txt", O_RDONLY, 0);
  if (fd == -1) {
    return -1;
  }
  close(fd);
  return read_fd(fd);
}

int read_in_nested_callee_after_close_bad() {
  int fd = open("hi.txt", O_RDONLY, 0);
  if (fd == -1) {
    return -1;
  }
  close(fd);
  return read_fd_indirect(fd);
}

int read_after_reopen_ok() {
  int fd = open("hi.txt", O_RDONLY, 0);
  if (fd == -1) {
    return -1;
  }
  close(fd);
  fd = open("hi.txt", O_RDONLY, 0);
  if (fd == -1) {
    return -1;
  }
  int ret = read_fd(fd);
  close(fd);
  return ret;
}

int read_stdin_ok() {
  char buf[4];
  return read(STDIN_FILENO, buf, sizeof(buf));
}

int write_stdout_ok() {
  char buf[4] = {0};
  return write(STDOUT_FILENO, buf, sizeof(buf));
}

int read_fd_constants_ok() {
  return read_fd(STDIN_FILENO) + read_fd(STDERR_FILENO) + read_fd(-1) +
         read_fd_indirect(STDIN_FILENO) + read_fd_indirect(STDERR_FILENO);
}

int ioctl_writes_argument_ok(int fd) {
  int arg;
  if (ioctl(fd, 42, &arg) == -1) {
    return -1;
  }
  return arg;
}

void fcntl_twice_equal_ok(int fd) {
  if (fcntl(fd, F_GETFL) != fcntl(fd, F_GETFL)) {
    int* p = NULL;
    *p = 42;
  }
}

void close_negative_fd_continues_bad() {
  close(-1);
  int* p = NULL;
  *p = 42;
}

void close_negative_fd_fails_ok() {
  if (close(-1) != -1) {
    int* p = NULL;
    *p = 42;
  }
}

void close_negative_fd_in_callee_continues_bad() {
  close_fd(-1);
  int* p = NULL;
  *p = 42;
}

void close_failed_open_continues_bad() {
  int fd = open("hi.txt", O_RDONLY, 0);
  close(fd);
  if (fd == -1) {
    int* p = NULL;
    *p = 42;
  }
}

void close_stdout_continues_bad() {
  close(STDOUT_FILENO);
  int* p = NULL;
  *p = 42;
}

int fsync_after_fdopen_ok() {
  int fd = open("hi.txt", O_WRONLY, 0);
  if (fd == -1) {
    return -1;
  }
  FILE* f = fdopen(fd, "w");
  if (f == NULL) {
    close(fd);
    return -1;
  }
  fflush(f);
  int ret = fsync(fd);
  fclose(f);
  return ret;
}

FILE* stream_of_fd(int fd) { return fdopen(fd, "r"); }

void fdopen_in_callee_ok() {
  int fd = open("hi.txt", O_RDONLY, 0);
  if (fd == -1) {
    return;
  }
  FILE* f = stream_of_fd(fd);
  if (f == NULL) {
    close(fd);
    return;
  }
  fclose(f);
}

void close_in_callee_after_fdopen_bad() {
  int fd = open("hi.txt", O_RDONLY, 0);
  if (fd == -1) {
    return;
  }
  FILE* f = fdopen(fd, "r");
  if (f == NULL) {
    close(fd);
    return;
  }
  close_fd(fd);
  fclose(f);
}

void read_then_close_fd(int fd) {
  char c;
  read(fd, &c, 1);
  close(fd);
}

void fdopen_then_callee_read_close_bad() {
  int fd = open("hi.txt", O_RDONLY, 0);
  if (fd == -1) {
    return;
  }
  FILE* f = fdopen(fd, "r");
  if (f == NULL) {
    close(fd);
    return;
  }
  read_then_close_fd(fd);
  fclose(f);
}

void fdopen_after_close_bad() {
  int fd = open("hi.txt", O_RDONLY, 0);
  if (fd == -1) {
    return;
  }
  close(fd);
  FILE* f = fdopen(fd, "r");
  if (f != NULL) {
    fclose(f);
  }
}

void fdopen_stdout_continues_bad() {
  FILE* f = fdopen(STDOUT_FILENO, "w");
  if (f != NULL) {
    fclose(f);
    int* p = NULL;
    *p = 42;
  }
}

// unknown: calls to it are assumed to return the same value for the same
// arguments, but not a value that has been closed since
int get_descriptor(void);

int close_unknown_descriptors_in_loop_ok(int n) {
  for (int i = 0; i < n; i++) {
    int fd = get_descriptor();
    if (fd < 0) {
      return -1;
    }
    close(fd);
  }
  return 0;
}

int close_unknown_descriptors_in_callee_in_loop_ok(int n) {
  for (int i = 0; i < n; i++) {
    int fd = get_descriptor();
    if (fd < 0) {
      return -1;
    }
    close_fd(fd);
  }
  return 0;
}

int get_descriptor_indirect() { return get_descriptor(); }

void close_unknown_descriptors_one_after_the_other_ok() {
  int fd1 = get_descriptor_indirect();
  close(fd1);
  int fd2 = get_descriptor_indirect();
  close(fd2);
}

void double_close_unknown_descriptor_bad() {
  int fd = get_descriptor();
  if (fd < 0) {
    return;
  }
  close(fd);
  close(fd);
}

void close_unknown_descriptor_in_loop_bad(int n) {
  int fd = get_descriptor();
  if (fd < 0) {
    return;
  }
  for (int i = 0; i < n; i++) {
    close(fd);
  }
}

// both calls happen before the first close() so they are still assumed to
// return the same descriptor
void FP_close_two_unknown_descriptors_ok() {
  int fd1 = get_descriptor();
  int fd2 = get_descriptor();
  if (fd1 < 0 || fd2 < 0) {
    return;
  }
  close(fd1);
  close(fd2);
}

// descriptor numbers are reused by open() and dup(), so constant descriptors
// such as STDOUT_FILENO or 1, also when stored in a variable, are not tracked
// as closed
int FN_write_after_close_stdout_bad() {
  close(STDOUT_FILENO);
  char buf[4] = {0};
  return write(STDOUT_FILENO, buf, sizeof(buf));
}

int FN_literal_fd_write_after_close_bad() {
  int fd = 1;
  close(fd);
  char buf[4] = {0};
  return write(fd, buf, sizeof(buf));
}

// dup2() makes fd refer to an open file again but is not modelled, so fd stays
// closed
int FP_dup2_after_close_ok(int fd, int other) {
  close(fd);
  if (dup2(other, fd) == -1) {
    return -1;
  }
  char buf[4];
  return read(fd, buf, sizeof(buf));
}

// the new descriptors replace the standard ones for the rest of the process,
// but are reported as leaked
void FP_daemonize_close_std_fds_ok() {
  close(STDIN_FILENO);
  close(STDOUT_FILENO);
  close(STDERR_FILENO);
  int fd = open("/dev/null", O_RDWR, 0);
  dup(fd);
  dup(fd);
}

// A descriptor the process keeps as one of its standard streams is not leaked. The daemonize
// idiom moves a descriptor onto 0, 1 and 2 and then closes the source only when it is not
// itself one of them: if a standard stream was already closed, open returns it and keeping it
// is the whole point.
void retain_standard_fd_ok(void) {
  int fd = open("/dev/null", O_RDWR, 0);
  if (fd < 0) {
    return;
  }
  if (fd > 2) {
    close(fd);
    return;
  }
  // fd is 0, 1 or 2 here and is deliberately retained
}

// the mirror, and the control that keeps the rule honest: the descriptor is known NOT to be a
// standard one and nothing closes it
void retain_nonstandard_fd_bad(void) {
  int fd = open("/dev/null", O_RDWR, 0);
  if (fd < 0) {
    return;
  }
  if (fd <= 2) {
    close(fd);
    return;
  }
  // fd > 2 here and is leaked
}

// the whole reported shape: onto all three standard streams, closing the source only when it
// is not one of them
void daemonize_standard_streams_ok(void) {
  int fd = open("/dev/null", O_RDWR, 0);
  if (fd < 0) {
    return;
  }
  dup2(fd, STDIN_FILENO);
  dup2(fd, STDOUT_FILENO);
  dup2(fd, STDERR_FILENO);
  if (fd > STDERR_FILENO) {
    close(fd);
  }
}

// the same without the guard, so the source is always closed
void daemonize_always_closing_source_ok(void) {
  int fd = open("/dev/null", O_RDWR, 0);
  if (fd < 0) {
    return;
  }
  dup2(fd, STDIN_FILENO);
  dup2(fd, STDOUT_FILENO);
  dup2(fd, STDERR_FILENO);
  close(fd);
}

// dup2 leaves the SOURCE open. Nothing here says the source is a standard stream, so moving it
// onto one does not excuse never closing it.
void dup2_onto_standard_stream_source_left_open_bad(const char* path) {
  int fd = open(path, O_RDONLY, 0);
  if (fd < 0) {
    return;
  }
  dup2(fd, STDOUT_FILENO);
}

// and the same source, closed
void dup2_onto_standard_stream_source_closed_ok(const char* path) {
  int fd = open(path, O_RDONLY, 0);
  if (fd < 0) {
    return;
  }
  dup2(fd, STDOUT_FILENO);
  close(fd);
}

// The narrowing happens in a callee: the helper gives back anything that is already a standard
// stream and closes everything else. Whether the caller still knows the descriptor it kept is
// in range depends on the helper's summary carrying that constraint out with the return value.
static int keep_only_standard(int fd) {
  if (fd > 2) {
    close(fd);
    return -1;
  }
  return fd;
}

void B3_narrowed_in_callee_ok(void) {
  int fd = open("/dev/null", O_RDWR, 0);
  if (fd < 0) {
    return;
  }
  keep_only_standard(fd);
}

// and the twin that makes the silence above readable: the same shape with a helper that
// narrows nothing, so the caller knows no more about the descriptor than before the call and
// it is reported exactly as any other unclosed one would be
static int keep_anything(int fd) { return fd; }

void B3_not_narrowed_in_callee_bad(void) {
  int fd = open("/dev/null", O_RDWR, 0);
  if (fd < 0) {
    return;
  }
  keep_anything(fd);
}
