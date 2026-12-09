/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <fcntl.h>
#include <stdlib.h>
#include <unistd.h>

// Each test after the first keeps two allocations in the same state when the
// procedure returns. Pulse reports one leak per state: its leak scan stops at
// the first leaked allocation it meets, and it meets the most recent
// allocation first. So tracking a new kind of allocation, such as the
// descriptor returned by fcntl(F_DUPFD), which is not tracked today, must not
// hide the leak of the memory or the descriptor allocated before it.

// true positive control: the memory leak on its own
void malloc_leak_alone_bad(void) {
  int* p = malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
}

// the same memory leak, with a duplicated descriptor leaked after it
void malloc_leak_then_duplicate_bad(int fd) {
  int* p = malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  int copy = fcntl(fd, F_DUPFD, 3);
}

// a descriptor leak, with a duplicated descriptor leaked after it
void open_leak_then_duplicate_bad(int fd) {
  int own = open("file.txt", O_RDONLY);
  if (own == -1) {
    return;
  }
  int copy = fcntl(fd, F_DUPFD, 3);
}

// the duplicate made first: the memory leak is met first
void duplicate_then_malloc_leak_bad(int fd) {
  int copy = fcntl(fd, F_DUPFD, 3);
  int* p = malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
}

// the duplicate closed: the memory leak beside it is reported
void malloc_leak_beside_closed_duplicate_bad(int fd) {
  int* p = malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  int copy = fcntl(fd, F_DUPFD, 3);
  if (copy != -1) {
    close(copy);
  }
}

void malloc_and_duplicate_released_ok(int fd) {
  int* p = malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  int copy = fcntl(fd, F_DUPFD, 3);
  if (copy != -1) {
    close(copy);
  }
  free(p);
}

// memory and a descriptor, both tracked, leaked in the same state: only the
// one allocated last is reported, the descriptor here...
void malloc_then_open_leaked_bad(void) {
  int* p = malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  int own = open("file.txt", O_RDONLY);
  if (own == -1) {
    free(p);
    return;
  }
}

// ...and the memory here
void open_then_malloc_leaked_bad(void) {
  int own = open("file.txt", O_RDONLY);
  if (own == -1) {
    return;
  }
  int* p = malloc(sizeof(int));
  if (p == NULL) {
    close(own);
    return;
  }
}
