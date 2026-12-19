/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdint.h>
#include <stdlib.h>
int ioctl(int fd, unsigned long request, ...);

/* ioctl fails with -1, and for a request such as BLKSSZGET it writes the integer
   its argument points to only when it succeeds: the _Good functions read it where
   it succeeded, the _Bad ones where it failed or without checking, so they still
   read 0 */

#define GET_SIZE 0x1268 /* BLKSSZGET */

int ne_zero_Good(int fd) {
  uint32_t size = 0;
  if (ioctl(fd, GET_SIZE, &size) != 0) {
    return -1;
  }
  uint8_t* buf = (uint8_t*)malloc(size);
  if (!buf) {
    return -1;
  }
  buf[16] = 1;
  free(buf);
  return 0;
}

int truthy_Good(int fd) {
  unsigned n = 0;
  if (ioctl(fd, GET_SIZE, &n)) {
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

int lt_zero_Good(int fd) {
  unsigned n = 0;
  if (ioctl(fd, GET_SIZE, &n) < 0) {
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

int eq_minus_one_Good(int fd) {
  unsigned n = 0;
  if (ioctl(fd, GET_SIZE, &n) == -1) {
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

int eq_zero_then_Good(int fd) {
  unsigned n = 0;
  if (ioctl(fd, GET_SIZE, &n) == 0) {
    char* p = malloc(n);
    if (!p) {
      return -1;
    }
    p[1] = 0;
    free(p);
    return 0;
  }
  return -1;
}

int result_in_local_Good(int fd) {
  unsigned n = 0;
  int r = ioctl(fd, GET_SIZE, &n);
  if (r) {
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

int assigned_in_condition_Good(int fd) {
  unsigned n = 0;
  int r;
  if ((r = ioctl(fd, GET_SIZE, &n)) < 0) {
    return r;
  }
  char* p = malloc(n);
  if (!p) {
    return -1;
  }
  p[1] = 0;
  free(p);
  return 0;
}

struct sizes {
  unsigned len;
  unsigned count;
};

int struct_field_Good(int fd) {
  struct sizes s = {0, 0};
  if (ioctl(fd, GET_SIZE, &s.len) != 0) {
    return -1;
  }
  char* p = malloc(s.len);
  if (!p) {
    return -1;
  }
  p[1] = 0;
  free(p);
  return 0;
}

/* every logical block size is at least 512 */
int sector_size_index_Bad(int fd) {
  int n = 8;
  char a[8] = {0};
  if (ioctl(fd, GET_SIZE, &n) != 0) {
    return 0;
  }
  return a[n];
}

int sector_size_not_zero_Good(int fd) {
  int n = 8;
  char a[8] = {0};
  if (ioctl(fd, GET_SIZE, &n) == 0 && n == 0) {
    return a[n + 8];
  }
  return 0;
}

static int get_size(int fd, unsigned* out) { return ioctl(fd, GET_SIZE, out); }

/* only an output that is a local of the caller of ioctl is followed */
int FP_wrapper_Good(int fd) {
  unsigned n = 0;
  if (get_size(fd, &n) != 0) {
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

int unchecked_Bad(int fd) {
  unsigned n = 0;
  ioctl(fd, GET_SIZE, &n);
  char* p = malloc(n);
  if (!p) {
    return -1;
  }
  p[1] = 0;
  free(p);
  return 0;
}

int ne_zero_failed_Bad(int fd) {
  unsigned n = 0;
  if (ioctl(fd, GET_SIZE, &n) != 0) {
    char* p = malloc(n);
    if (!p) {
      return -1;
    }
    p[1] = 0;
    free(p);
  }
  return 0;
}

int result_in_local_failed_Bad(int fd) {
  unsigned n = 0;
  int r = ioctl(fd, GET_SIZE, &n);
  if (r == -1) {
    char* p = malloc(n);
    if (!p) {
      return -1;
    }
    p[1] = 0;
    free(p);
  }
  return 0;
}

int wrapper_failed_Bad(int fd) {
  unsigned n = 0;
  if (get_size(fd, &n) < 0) {
    char* p = malloc(n);
    if (!p) {
      return -1;
    }
    p[1] = 0;
    free(p);
  }
  return 0;
}

int passed_by_value_Bad(int fd) {
  unsigned n = 0;
  if (ioctl(fd, GET_SIZE, n) != 0) {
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

int overwritten_after_success_Bad(int fd) {
  unsigned n = 0;
  if (ioctl(fd, GET_SIZE, &n) != 0) {
    return -1;
  }
  n = 0;
  char* p = malloc(n);
  if (!p) {
    return -1;
  }
  p[1] = 0;
  free(p);
  return 0;
}

int array_length_unchanged_Bad(int fd) {
  char name[8];
  if (ioctl(fd, GET_SIZE, name) != 0) {
    return -1;
  }
  return name[8];
}
