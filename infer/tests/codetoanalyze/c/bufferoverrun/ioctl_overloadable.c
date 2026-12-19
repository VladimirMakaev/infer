/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdlib.h>

/* Bionic declares ioctl twice: the overload taking an unsigned request is
   renamed to the same symbol. */
int ioctl(int fd, int request, ...);
int ioctl(int fd, unsigned request, ...) __attribute__((overloadable))
__asm__("ioctl");

int unsigned_request_Good(int fd) {
  unsigned n = 0;
  if (ioctl(fd, 0x1268u, &n) != 0) {
    return -1;
  }
  char* p = malloc(n);
  if (!p) {
    return -1;
  }
  p[1] = 0;
  free(p);
  return 0;
}

int unsigned_request_failed_Bad(int fd) {
  unsigned n = 0;
  if (ioctl(fd, 0x1268u, &n) != 0) {
    char* p = malloc(n);
    if (!p) {
      return -1;
    }
    p[1] = 0;
    free(p);
  }
  return 0;
}
