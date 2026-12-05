/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>
#include <stdlib.h>
#include <string.h>

/* A conversion to _Bool gives 0 or 1: whether its operand is non-zero. */

int bool_conv_of_constant_is_one_ok(void) {
  _Bool b = 16;
  if (b != 1) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

int bool_conv_of_constant_is_one_bad(void) {
  _Bool b = 16;
  if (b == 1) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

int bool_conv_of_zero_is_zero_bad(void) {
  _Bool b = 0;
  if (b == 0) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

int bool_conv_of_known_nonzero_variable_ok(int n) {
  if (n == 16) {
    _Bool b = n;
    if (b != 1) {
      int* p = NULL;
      return *p;
    }
  }
  return 0;
}

int bool_conv_of_known_nonzero_variable_bad(int n) {
  if (n == 16) {
    _Bool b = n;
    if (b == 1) {
      int* p = NULL;
      return *p;
    }
  }
  return 0;
}

int bool_conv_of_zero_variable_bad(int n) {
  _Bool b = n;
  if (n == 0 && b == 0) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

/* The conversion of a value not known to be a constant is the identity: the conversion is not
   known to be 1 when the value is found to be 16 only later. */
int FP_bool_conv_of_variable_later_nonzero_ok(int n) {
  _Bool b = n;
  if (n == 16 && b != 1) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

/* the destination holds the converted value of a conditional operator, not that of an arm */
int bool_conv_of_conditional_is_one_ok(int x) {
  _Bool b = x ? 16 : 2;
  if (b != 1) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

int bool_conv_of_conditional_is_one_bad(int x) {
  _Bool b = x ? 16 : 2;
  if (b == 1) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

/* a converted value keeps the taint of its operand */
int int_source(void);
void sink_int(int);

_Bool bool_of_int(int n) { return n; }

void bool_conv_of_tainted_value_bad(void) { sink_int((_Bool)int_source()); }

void bool_conv_of_tainted_local_bad(void) {
  _Bool b = int_source();
  sink_int(b);
}

void bool_returned_of_tainted_value_bad(void) { sink_int(bool_of_int(int_source())); }

void bool_conv_of_untainted_value_ok(int n) { sink_int((_Bool)n); }

/* a value known to be 16 converts to 1, which keeps the taint; the constant 1 does not get it */
void bool_conv_of_known_tainted_value_bad(void) {
  int n = int_source();
  if (n == 16) {
    sink_int((_Bool)n);
  }
}

void bool_conv_of_known_tainted_value_leaves_one_ok(void) {
  int n = int_source();
  if (n == 16) {
    _Bool b = n;
    sink_int(1);
    (void)b;
  }
}

/* (_Bool)sizeof(...) is a size of one byte, not of the whole object */
struct bool_size_pair {
  int code;
  int* ptr;
};

static int bool_size_global;

int memset_bool_sizeof_keeps_pointer_ok(void) {
  struct bool_size_pair s = {1, &bool_size_global};
  memset(&s, 0, (_Bool)sizeof s);
  return *s.ptr;
}

int memset_bool_literal_size_keeps_pointer_ok(void) {
  struct bool_size_pair s = {1, &bool_size_global};
  memset(&s, 0, (_Bool)16);
  return *s.ptr;
}

int memcpy_bool_sizeof_keeps_pointer_ok(void) {
  struct bool_size_pair src = {0, NULL};
  struct bool_size_pair dst = {1, &bool_size_global};
  memcpy(&dst, &src, (_Bool)sizeof src);
  return *dst.ptr;
}

/* Only a [sizeof] size names the type written, so a write of one byte gives the whole destination
   unknown contents, as for a literal size of 1: the pointer left null is forgotten. */
int FN_memset_bool_sizeof_keeps_null_pointer_bad(void) {
  struct bool_size_pair s = {1, NULL};
  memset(&s, 0, (_Bool)sizeof s);
  return *s.ptr;
}

int FN_memcpy_bool_sizeof_keeps_null_pointer_bad(void) {
  struct bool_size_pair src = {0, NULL};
  struct bool_size_pair dst = {1, NULL};
  memcpy(&dst, &src, (_Bool)sizeof src);
  return *dst.ptr;
}

int memset_whole_sizeof_null_pointer_bad(void) {
  struct bool_size_pair s = {1, &bool_size_global};
  memset(&s, 0, sizeof s);
  return *s.ptr;
}

int memcpy_whole_sizeof_null_pointer_bad(void) {
  struct bool_size_pair src = {0, NULL};
  struct bool_size_pair dst = {1, &bool_size_global};
  memcpy(&dst, &src, sizeof src);
  return *dst.ptr;
}

/* The guard holds, as (_Bool)2 is 1: p is a fresh allocation, and realloc(p, 0) may free it and
   return NULL, which is then dereferenced. */
void nonnull_bool_guard_bad(void) {
  int x = 2;
  int* p = NULL;
  if ((int)(_Bool)x != x) {
    p = malloc(sizeof(*p));
    if (!p) {
      return;
    }
  }
  int* q = realloc(p, 0);
  *q = 1;
  free(q);
}
