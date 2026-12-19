/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdint.h>
#include <stdlib.h>
extern "C" int ioctl(int fd, unsigned long request, ...);
#include <vector>

// ioctl fails with -1, and for a request such as BLKSSZGET it writes the integer
// its argument points to only when it succeeds: the _Good functions read it where
// it succeeded, the _Bad ones where it failed or without checking, so they still
// read 0

#define GET_SIZE 0x1268 // BLKSSZGET

int ioctl_ne_zero_Good(int fd) {
  uint32_t size = 0;
  if (ioctl(fd, GET_SIZE, &size) != 0) {
    return -1;
  }
  uint8_t* buf = static_cast<uint8_t*>(malloc(size));
  if (!buf) {
    return -1;
  }
  buf[16] = 1;
  free(buf);
  return 0;
}

int ioctl_result_in_local_Good(int fd) {
  unsigned n = 0;
  int r = ioctl(fd, GET_SIZE, &n);
  if (r != 0) {
    return -1;
  }
  char* p = static_cast<char*>(malloc(n));
  if (!p) {
    return -1;
  }
  p[1] = 0;
  free(p);
  return 0;
}

int ioctl_vector_Good(int fd) {
  unsigned n = 0;
  if (ioctl(fd, GET_SIZE, &n) < 0) {
    return -1;
  }
  std::vector<char> v(n);
  v[1] = 0;
  return 0;
}

int ioctl_new_array_Good(int fd) {
  unsigned n = 0;
  if (ioctl(fd, GET_SIZE, &n)) {
    return -1;
  }
  char* p = new char[n];
  p[1] = 0;
  delete[] p;
  return 0;
}

int ioctl_unchecked_Bad(int fd) {
  unsigned n = 0;
  ioctl(fd, GET_SIZE, &n);
  char* p = static_cast<char*>(malloc(n));
  if (!p) {
    return -1;
  }
  p[1] = 0;
  free(p);
  return 0;
}

int ioctl_ne_zero_failed_Bad(int fd) {
  unsigned n = 0;
  if (ioctl(fd, GET_SIZE, &n) != 0) {
    char* p = static_cast<char*>(malloc(n));
    if (!p) {
      return -1;
    }
    p[1] = 0;
    free(p);
  }
  return 0;
}

int ioctl_vector_failed_Bad(int fd) {
  unsigned n = 0;
  if (ioctl(fd, GET_SIZE, &n) == -1) {
    std::vector<char> v(n);
    v[1] = 0;
  }
  return 0;
}

struct IoctlInfo {
  char tag[8];
  int v;
};

int ioctl_embedded_member_Bad(int fd) {
  IoctlInfo info;
  info.v = 0;
  if (::ioctl(fd, GET_SIZE, &info) != 0) {
    return -1;
  }
  return info.tag[8];
}
