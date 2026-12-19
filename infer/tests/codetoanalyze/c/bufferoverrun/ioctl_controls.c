/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdint.h>
#include <stdlib.h>
int ioctl(int fd, unsigned long request, ...);
void* memcpy(void* dst, const void* src, unsigned long n);

/* What ioctl may not be assumed to have written: other requests, other kinds of
   output, outputs written after the call, results changed or compared after a
   conversion, and joins with the paths where it failed. */

#define BLKSSZGET 0x1268
#define FIONREAD 0x541B /* may write 0 */
#define FIONBIO 0x5421 /* reads its argument */
#define TIOCGWINSZ 0x5413 /* writes a struct */
#define EVIOCGNAME_8 0x80084506 /* writes up to 8 bytes, returns their count */

int input_only_Bad(int fd) {
  int enable = 1;
  char buf[1] = {0};
  if (ioctl(fd, FIONBIO, &enable) != 0) {
    return 0;
  }
  return buf[enable];
}

int input_only_Good(int fd) {
  int enable = 1;
  char buf[4] = {0};
  if (ioctl(fd, FIONBIO, &enable) != 0) {
    return 0;
  }
  if (enable == 7) {
    return buf[enable];
  }
  return 0;
}

int may_write_zero_Bad(int fd) {
  int n = 0;
  char buf[1] = {0};
  if (ioctl(fd, FIONREAD, &n) != 0) {
    return 0;
  }
  return buf[n - 1];
}

int narrowed_request_Bad(int fd) {
  int n = 0;
  if (ioctl(fd, 0x126e - ((unsigned char)0x600 >> 8), &n) != 0) {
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

int wide_output_Bad(int fd) {
  uint64_t n = 0x100000000;
  char buf[1] = {0};
  if (ioctl(fd, BLKSSZGET, &n) != 0) {
    return 0;
  }
  return buf[n >> 32];
}

struct winsize_like {
  unsigned short ws_row;
  unsigned short ws_col;
};

int struct_output_field_stored_Bad(int fd) {
  struct winsize_like ws = {0, 0};
  char buf[4] = {0};
  int r = ioctl(fd, TIOCGWINSZ, &ws);
  ws.ws_col = 8;
  if (r != 0) {
    return 0;
  }
  return buf[ws.ws_col];
}

int struct_output_field_stored_Good(int fd) {
  struct winsize_like ws = {0, 0};
  char buf[4] = {0};
  int r = ioctl(fd, TIOCGWINSZ, &ws);
  ws.ws_col = 1;
  if (r != 0) {
    return 0;
  }
  if (ws.ws_col == 8) {
    return buf[ws.ws_col];
  }
  return 0;
}

int stored_before_check_Bad(int fd) {
  int n = 0;
  int r = ioctl(fd, BLKSSZGET, &n);
  n = 0;
  if (r != 0) {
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

int stored_through_alias_before_check_Bad(int fd) {
  int n = 0;
  int* q = &n;
  int r = ioctl(fd, BLKSSZGET, &n);
  *q = 0;
  if (r != 0) {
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

struct holder {
  int n;
};

int enclosing_struct_stored_after_check_Bad(int fd) {
  struct holder h = {0};
  struct holder zero = {0};
  if (ioctl(fd, BLKSSZGET, &h.n) != 0) {
    return -1;
  }
  h = zero;
  char* p = malloc(h.n);
  if (!p) {
    return -1;
  }
  p[1] = 0;
  free(p);
  return 0;
}

static void set_zero(int* p) { *p = 0; }

int callee_stores_before_check_Bad(int fd) {
  int n = 0;
  int r = ioctl(fd, BLKSSZGET, &n);
  set_zero(&n);
  if (r != 0) {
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

static unsigned* escaped_size;

static void reset_escaped_size(void) { *escaped_size = 0; }

int callee_resets_escaped_output_Bad(int fd) {
  unsigned n = 0;
  escaped_size = &n;
  if (ioctl(fd, BLKSSZGET, &n) != 0) {
    return -1;
  }
  reset_escaped_size();
  char* p = malloc(n);
  if (!p) {
    return -1;
  }
  p[1] = 0;
  free(p);
  return 0;
}

struct size_ref {
  unsigned* p;
};

static void reset_through_ref(struct size_ref* r) { *r->p = 0; }

int callee_resets_output_through_struct_Bad(int fd) {
  unsigned n = 0;
  struct size_ref r;
  r.p = &n;
  if (ioctl(fd, BLKSSZGET, &n) != 0) {
    return -1;
  }
  reset_through_ref(&r);
  char* p = malloc(n);
  if (!p) {
    return -1;
  }
  p[1] = 0;
  free(p);
  return 0;
}

static unsigned global_size;

static void reset_global_size(void) { global_size = 0; }

int callee_resets_global_output_Bad(int fd) {
  global_size = 0;
  if (ioctl(fd, BLKSSZGET, &global_size) != 0) {
    return -1;
  }
  reset_global_size();
  char* p = malloc(global_size);
  if (!p) {
    return -1;
  }
  p[1] = 0;
  free(p);
  return 0;
}

union output {
  unsigned n;
  unsigned alias;
};

int union_member_stored_after_check_Bad(int fd) {
  union output u;
  u.n = 0;
  if (ioctl(fd, BLKSSZGET, &u.n) != 0) {
    return -1;
  }
  u.alias = 0;
  char* p = malloc(u.n);
  if (!p) {
    return -1;
  }
  p[1] = 0;
  free(p);
  return 0;
}

int failure_converted_to_unsigned_Bad(int fd) {
  int n = 0;
  int r = ioctl(fd, BLKSSZGET, &n);
  if ((unsigned int)r != 4294967295u) {
    return 0;
  }
  char* p = malloc(n);
  if (!p) {
    return -1;
  }
  p[1] = 0;
  free(p);
  return 0;
}

int failure_truncated_to_unsigned_char_Bad(int fd) {
  int n = 0;
  int r = ioctl(fd, BLKSSZGET, &n);
  if ((unsigned char)r != 255) {
    return 0;
  }
  char* p = malloc(n);
  if (!p) {
    return -1;
  }
  p[1] = 0;
  free(p);
  return 0;
}

int failure_stored_as_bool_Bad(int fd) {
  int n = 0;
  _Bool failed = ioctl(fd, BLKSSZGET, &n);
  if (failed == 1) {
    char* p = malloc(n);
    if (!p) {
      return -1;
    }
    p[1] = 0;
    free(p);
  }
  return 0;
}

int failure_stored_as_unsigned_Bad(int fd) {
  int n = 0;
  unsigned r = ioctl(fd, BLKSSZGET, &n);
  if (r == 4294967295u) {
    char* p = malloc(n);
    if (!p) {
      return -1;
    }
    p[1] = 0;
    free(p);
  }
  return 0;
}

int failure_read_as_unsigned_Bad(int fd) {
  int n = 0;
  int r = ioctl(fd, BLKSSZGET, &n);
  unsigned* u = (unsigned*)&r;
  if (*u == 4294967295u) {
    char* p = malloc(n);
    if (!p) {
      return -1;
    }
    p[1] = 0;
    free(p);
  }
  return 0;
}

int failure_unsigned_arithmetic_Bad(int fd) {
  int n = 0;
  int r = ioctl(fd, BLKSSZGET, &n);
  if (r - 4294967295u == 0) {
    char* p = malloc(n);
    if (!p) {
      return -1;
    }
    p[1] = 0;
    free(p);
  }
  return 0;
}

static void clear_status(int* status) { *status = 0; }

int status_changed_by_callee_Bad(int fd) {
  int n = 0;
  int r = ioctl(fd, BLKSSZGET, &n);
  clear_status(&r);
  if (r != 0) {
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

union status {
  int r;
  unsigned u;
};

int status_union_member_stored_Bad(int fd) {
  int n = 0;
  union status s;
  s.r = ioctl(fd, BLKSSZGET, &n);
  s.u = 0;
  if (s.r != 0) {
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

int failure_Bad(int fd) {
  int n = 0;
  if (ioctl(fd, BLKSSZGET, &n) != -1) {
    return 0;
  }
  char* p = malloc(n);
  if (!p) {
    return -1;
  }
  p[1] = 0;
  free(p);
  return 0;
}

struct name {
  char bytes[8];
};

int array_output_Bad(int fd) {
  struct name name = {{0}};
  int index = 8;
  if (ioctl(fd, EVIOCGNAME_8, &name.bytes) <= 0) {
    return 0;
  }
  return name.bytes[index];
}

int one_of_two_outputs_Bad(int fd, int choose) {
  int left = 8;
  int right = 8;
  int* out = choose ? &left : &right;
  char buf[4] = {0};
  if (ioctl(fd, BLKSSZGET, out) != 0) {
    return 0;
  }
  int a = buf[left];
  int b = buf[right];
  return a + b;
}

struct ifreq_like {
  char name[16];
  int flags;
};

int embedded_array_Bad(int fd) {
  struct ifreq_like r;
  r.flags = 0;
  if (ioctl(fd, BLKSSZGET, &r) != 0) {
    return -1;
  }
  return r.name[16];
}

void embedded_array_copied_Bad(int fd) {
  struct ifreq_like r;
  char dst[32];
  if (ioctl(fd, BLKSSZGET, &r) < 0) {
    return;
  }
  memcpy(dst, r.name, 20);
}

int failure_stored_then_joined_Bad(int fd) {
  unsigned n = 0;
  if (ioctl(fd, BLKSSZGET, &n) < 0) {
    n = 0;
  }
  char* p = malloc(n);
  if (!p) {
    return -1;
  }
  p[1] = 0;
  free(p);
  return 0;
}

int success_joined_with_failure_Bad(int fd) {
  unsigned n = 0;
  if (ioctl(fd, BLKSSZGET, &n) == 0) {
    if (n > 4096) {
      return -1;
    }
  }
  char* p = malloc(n);
  if (!p) {
    return -1;
  }
  p[1] = 0;
  free(p);
  return 0;
}

int unknown_request_Bad(int fd, unsigned long request) {
  unsigned n = 0;
  if (ioctl(fd, request, &n) != 0) {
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

int result_copied_twice_Good(int fd) {
  unsigned n = 0;
  int r = ioctl(fd, BLKSSZGET, &n);
  int s = r;
  if (s != 0) {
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

/* the loop exit joins the paths where ioctl failed three times */
int FP_retry_loop_Good(int fd) {
  unsigned n = 0;
  int i;
  for (i = 0; i < 3; i++) {
    if (ioctl(fd, BLKSSZGET, &n) == 0) {
      break;
    }
  }
  if (i == 3) {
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
