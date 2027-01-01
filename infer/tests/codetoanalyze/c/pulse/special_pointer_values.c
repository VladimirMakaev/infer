/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdint.h>
#include <stdlib.h>

// Some libraries give a few values of a pointer type to small integers: here
// "no error" is 0, two predefined errors are 2 and 4, and every other error is
// a heap block with a reference count. A block from malloc is never at such an
// address, so comparing it with these pointer constants must not take the
// branch that drops it.

struct special_error {
  int refs;
  int code;
};

#define SPECIAL_ERROR_NONE ((struct special_error*)0)
#define SPECIAL_ERROR_OOM ((struct special_error*)2)
#define SPECIAL_ERROR_CANCELLED ((struct special_error*)4)

static int special_error_is_special(struct special_error* err) {
  return err <= SPECIAL_ERROR_CANCELLED;
}

// an allocator wrapper that aborts instead of returning null
static void* special_error_alloc(size_t size) {
  void* p = malloc(size);
  if (p == NULL) {
    abort();
  }
  return p;
}

static struct special_error* special_error_create(int code) {
  struct special_error* err =
      (struct special_error*)special_error_alloc(sizeof(struct special_error));
  err->refs = 1;
  err->code = code;
  return err;
}

static struct special_error* special_error_ref(struct special_error* err) {
  if (!special_error_is_special(err)) {
    err->refs++;
  }
  return err;
}

static void special_error_unref(struct special_error* err) {
  if (special_error_is_special(err)) {
    return;
  }
  err->refs--;
  if (err->refs == 0) {
    free(err);
  }
}

// copy on write: a special error is replaced by a new block, and a shared
// block by a copy that takes over the caller's reference
static struct special_error* special_error_set_code(struct special_error* err,
                                                    int code) {
  struct special_error* out;
  if (special_error_is_special(err)) {
    out = special_error_create(code);
  } else if (err->refs == 1) {
    out = err;
  } else {
    out = special_error_create(err->code);
    special_error_unref(err);
  }
  out->code = code;
  return out;
}

void created_error_unref_ok(void) {
  struct special_error* err = special_error_create(1);
  special_error_unref(err);
}

struct special_error* created_error_set_code_returned_ok(void) {
  return special_error_set_code(special_error_create(1), 2);
}

void malloc_block_tested_as_special_ok(void) {
  struct special_error* err =
      (struct special_error*)malloc(sizeof(struct special_error));
  if (special_error_is_special(err)) {
    return;
  }
  free(err);
}

void created_error_never_special_ok(void) {
  struct special_error* err = special_error_create(1);
  if (special_error_is_special(err)) {
    int* p = NULL;
    *p = 1;
  }
  special_error_unref(err);
}

// expected FP: an address converted to an integer is compared as an integer,
// which says nothing about a special pointer value
void FP_block_address_converted_full_width_ok(void) {
  int* p = (int*)malloc(sizeof(int));
  if (p == NULL) {
    return;
  }
  uintptr_t address = (uintptr_t)p;
  if (address < 4096) {
    return;
  }
  free(p);
}

// the special values themselves still take the special branch, and leaks and
// unbalanced references of allocated errors are still reported

void special_constant_is_special_bad(void) {
  if (special_error_is_special(SPECIAL_ERROR_OOM)) {
    int* p = NULL;
    *p = 1;
  }
}

void special_constant_unref_ok(void) {
  special_error_unref(SPECIAL_ERROR_CANCELLED);
  special_error_unref(SPECIAL_ERROR_NONE);
}

void alloc_wrapper_block_dropped_bad(void) {
  special_error_alloc(sizeof(int));
}

void created_error_dropped_bad(void) { special_error_create(1); }

void created_error_set_code_dropped_bad(void) {
  special_error_set_code(special_error_create(1), 2);
}

void created_error_unbalanced_ref_bad(void) {
  struct special_error* err = special_error_create(1);
  special_error_ref(err);
  special_error_unref(err);
}

// integers computed from an address, including its low bits, are not special
// pointer values and can be anything: these tests are feasible

void low_byte_of_block_tested_bad(void) {
  char* p = (char*)malloc(64);
  if (p == NULL) {
    return;
  }
  if ((unsigned char)(uintptr_t)p == 16) {
    int* q = NULL;
    *q = 1;
  }
  free(p);
}

void low_16_bits_of_block_tested_bad(void) {
  char* p = (char*)malloc(64);
  if (p == NULL) {
    return;
  }
  if ((unsigned short)(uintptr_t)p < 4096) {
    int* q = NULL;
    *q = 1;
  }
  free(p);
}

void low_32_bits_of_block_tested_bad(void) {
  char* p = (char*)malloc(64);
  if (p == NULL) {
    return;
  }
  if ((uint32_t)(uintptr_t)p < 4096) {
    int* q = NULL;
    *q = 1;
  }
  free(p);
}

static int special_low_byte_is(void* p, unsigned char byte) {
  return (unsigned char)(uintptr_t)p == byte;
}

void low_byte_of_block_tested_by_callee_bad(void) {
  char* p = (char*)malloc(64);
  if (p == NULL) {
    return;
  }
  if (special_low_byte_is(p, 16)) {
    int* q = NULL;
    *q = 1;
  }
  free(p);
}

struct special_low_bits {
  unsigned long long low : 8;
};

void low_byte_of_block_in_bit_field_bad(void) {
  struct special_low_bits bits;
  char* p = (char*)malloc(64);
  if (p == NULL) {
    return;
  }
  bits.low = (uintptr_t)p;
  if (bits.low == 16ULL) {
    int* q = NULL;
    *q = 1;
  }
  free(p);
}

void block_converted_directly_to_byte_bad(void) {
  char* p = (char*)malloc(64);
  if (p == NULL) {
    return;
  }
  if ((unsigned char)p == 16) {
    int* q = NULL;
    *q = 1;
  }
  free(p);
}

// conversions keep their value

void block_truncated_twice_ok(void) {
  char* p = (char*)malloc(64);
  if (p == NULL) {
    return;
  }
  unsigned char a = (unsigned char)(uintptr_t)p;
  unsigned char b = (unsigned char)(uintptr_t)p;
  if (a != b) {
    int* q = NULL;
    *q = 1;
  }
  free(p);
}

void guarded_integer_narrowed_ok(unsigned int n) {
  if (n < 4096 || n > 4100) {
    return;
  }
  unsigned short m = (unsigned short)n;
  if (m != n) {
    int* q = NULL;
    *q = 1;
  }
}

void guarded_integer_widened_ok(unsigned short n) {
  if (n < 4096 || n > 4100) {
    return;
  }
  unsigned int m = (unsigned int)n;
  if (m != n) {
    int* q = NULL;
    *q = 1;
  }
}

void block_address_round_trip_ok(void) {
  char* p = (char*)malloc(64);
  if (p == NULL) {
    return;
  }
  uintptr_t address = (uintptr_t)p;
  if ((char*)address != p) {
    int* q = NULL;
    *q = 1;
  }
  free(p);
}
