/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

/* Known false negatives and false positives. An unsigned load of an object declared with the
   signed integer type of the same width reads the same abstract value as the signed object, with
   the unsigned range attached to it. Reading x through an unsigned lvalue therefore makes x
   itself non-negative, so a later `x < 0` is decided false: the null dereference behind it is
   missed (the FN_ rows), and reads that do not constrain x are taken to (the FP_ rows). The rows
   flip when such a read yields x + 2^n * (x < 0) and leaves x alone; the other _bad rows are
   reported today and must stay so. */

#include <stddef.h>

// Reading a signed object through an unsigned lvalue of the same width reads its value converted
// to the unsigned type. The read must not make the object itself non-negative.

struct pair {
  int i;
  unsigned u;
};

int FN_read_through_pointer_then_negative_bad(int x) {
  unsigned* u = (unsigned*)&x;
  unsigned v = *u;
  if (x < 0) {
    int* p = NULL;
    return *p + (int)v;
  }
  return 0;
}

int FN_cast_read_then_negative_bad(int x) {
  unsigned v = *(unsigned*)&x;
  if (x < 0) {
    int* p = NULL;
    return *p + (int)v;
  }
  return 0;
}

int FN_field_read_then_negative_bad(struct pair* s) {
  unsigned v = *(unsigned*)&s->i;
  if (s->i < 0) {
    int* p = NULL;
    return *p + (int)v;
  }
  return 0;
}

int FN_read_through_signed_pointer_then_negative_bad(int x) {
  int* ip = &x;
  unsigned v = *(unsigned*)ip;
  if (x < 0) {
    int* p = NULL;
    return *p + (int)v;
  }
  return 0;
}

// [y] holds the same value as [x]
int read_of_copy_then_negative_bad(int x) {
  int y = x;
  unsigned v = *(unsigned*)&y;
  if (x < 0) {
    int* p = NULL;
    return *p + (int)v;
  }
  return 0;
}

// splitting on the sign of [x] is not a condition of the program: the bug stays manifest
int read_then_null_dereference_bad(int x) {
  unsigned v = *(unsigned*)&x;
  int* p = NULL;
  return *p + (int)v;
}

// [x] is known to be non-negative already: the read is [x]
int copied_unsigned_read_then_null_dereference_bad(unsigned n) {
  int x = n;
  unsigned v = *(unsigned*)&x;
  int* p = NULL;
  return *p + (int)v;
}

int FN_negative_read_is_large_bad(void) {
  int x = -1;
  if (*(unsigned*)&x == 0xffffffffu) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

int zero_read_is_zero_ok(void) {
  int x = 0;
  if (*(unsigned*)&x != 0u) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

int read_is_not_negative_ok(int x) {
  long long w = *(unsigned*)&x;
  if (w < 0) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

int get_int(void);

// a local variable, read through a pointer to it
int FP_local_read_through_pointer_is_not_negative_ok(void) {
  int x = get_int();
  unsigned* u = (unsigned*)&x;
  long long w = *u;
  if (w < 0) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

// the same, with [x] still in scope after the read
int FP_local_live_read_through_pointer_is_not_negative_ok(void) {
  int x = get_int();
  unsigned* u = (unsigned*)&x;
  long long w = *u;
  if (w < 0) {
    int* p = NULL;
    return *p;
  }
  return x;
}

// [x] is read as an [int] first
int FP_read_after_signed_read_is_not_negative_ok(int x) {
  int y = x;
  long long w = *(unsigned*)&x;
  if (w < 0) {
    int* p = NULL;
    return *p + y;
  }
  return 0;
}

// [x] is known to be negative when it is read as an [unsigned]: the read gives [x] and not
// [x + 2^32], so the test is decided on the negative value (the path used to be dropped here)
int FP_negative_read_is_large_ok(int x) {
  if (x < 0) {
    unsigned v = *(unsigned*)&x;
    if (v < 0x80000000u) {
      int* p = NULL;
      return *p;
    }
  }
  return 0;
}

int repeated_reads_agree_ok(int x) {
  unsigned* u = (unsigned*)&x;
  unsigned a = *u;
  unsigned b = *u;
  if (a != b) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

int read_after_sign_test_agrees_ok(int x) {
  if (x > 5) {
    unsigned v = *(unsigned*)&x;
    if (v != (unsigned)x) {
      int* p = NULL;
      return *p;
    }
  }
  return 0;
}

int sign_test_after_read_agrees_ok(int x) {
  unsigned v = *(unsigned*)&x;
  if (x > 5 && v != (unsigned)x) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

// reading as declared, and the signed twin, are unchanged

int read_as_declared_is_not_negative_ok(unsigned x) {
  unsigned* u = &x;
  long long w = *u;
  if (w < 0) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

int signed_read_then_negative_bad(int x) {
  int v = *(int*)&x;
  if (x < 0) {
    int* p = NULL;
    return *p + v;
  }
  return 0;
}

int unsigned_copy_then_signed_test_bad(int x) {
  unsigned u = x;
  if (x < 0) {
    int* p = NULL;
    return *p + (int)u;
  }
  return 0;
}

// a read of another width is unchanged: it still bounds [x] by the range of the read

int FN_narrow_read_then_large_bad(int x) {
  unsigned char c = *(unsigned char*)&x;
  if (x > 255) {
    int* p = NULL;
    return *p + c;
  }
  return 0;
}

// the type of the object read is only known for the local variables, parameters and fields that
// the access names

void copy_unsigned(unsigned* from, unsigned* to) { *to = *from; }

int FN_callee_read_then_negative_bad(int x) {
  unsigned v;
  copy_unsigned((unsigned*)&x, &v);
  if (x < 0) {
    int* p = NULL;
    return *p + (int)v;
  }
  return 0;
}

int FN_read_through_cast_parameter_then_negative_bad(int* ip) {
  unsigned v = *(unsigned*)ip;
  if (*ip < 0) {
    int* p = NULL;
    return *p + (int)v;
  }
  return 0;
}
