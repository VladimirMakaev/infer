/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>
#include <stdlib.h>
#include <string.h>

/* memcpy and memset write the bytes they are given: the fields of a record after those bytes keep
   the state they had, uninitialized ones included. */

struct prefix_pair {
  int code;
  int* ptr;
};

static int prefix_global;

int memcpy_prefix_then_read_bad(int n) {
  struct prefix_pair s;
  memcpy(&s, &n, sizeof n);
  return *s.ptr;
}

int memset_prefix_then_read_bad(void) {
  struct prefix_pair s;
  memset(&s, 0, offsetof(struct prefix_pair, ptr));
  return *s.ptr;
}

int memcpy_prefix_covered_field_ok(int n) {
  struct prefix_pair s;
  memcpy(&s, &n, sizeof n);
  return s.code;
}

int memset_prefix_covered_field_ok(void) {
  struct prefix_pair s;
  memset(&s, 0, offsetof(struct prefix_pair, ptr));
  return s.code;
}

/* the field after the prefix keeps the value it already had */
int memset_prefix_keeps_written_field_ok(void) {
  struct prefix_pair s = {1, &prefix_global};
  memset(&s, 0, offsetof(struct prefix_pair, ptr));
  return *s.ptr;
}

int memcpy_prefix_then_pointer_written_ok(int n) {
  struct prefix_pair s;
  memcpy(&s, &n, sizeof n);
  s.ptr = &prefix_global;
  return *s.ptr;
}

/* returned by value: the unset field is reported where the callee copies it out */
struct prefix_pair memcpy_prefix_result_bad(int n) {
  struct prefix_pair s;
  memcpy(&s, &n, sizeof n);
  return s;
}

struct prefix_pair memset_prefix_result_bad(void) {
  struct prefix_pair s;
  memset(&s, 0, offsetof(struct prefix_pair, ptr));
  return s;
}

/* controls: writes of the whole object */
int memcpy_whole_object_ok(void) {
  struct prefix_pair src = {1, &prefix_global};
  struct prefix_pair s;
  memcpy(&s, &src, sizeof s);
  return *s.ptr;
}

int memset_whole_object_ok(void) {
  struct prefix_pair s;
  memset(&s, 0, sizeof s);
  return s.code;
}

int memset_whole_object_null_bad(void) {
  struct prefix_pair s;
  memset(&s, 0, sizeof s);
  return *s.ptr;
}

int memset_constant_whole_object_ok(void) {
  struct prefix_pair s;
  memset(&s, 0, sizeof(struct prefix_pair));
  return s.code + (s.ptr == NULL);
}

/* A size that is not a constant is taken to cover the whole object: through a [void *] it is
   usually the size of the object, and anything else would report its fields as uninitialized. */
int memset_variable_size_ok(size_t n) {
  struct prefix_pair s;
  memset(&s, 0, n);
  return s.code + (s.ptr == NULL);
}

int bzero_whole_object_ok(void) {
  struct prefix_pair s;
  bzero(&s, sizeof s);
  return s.code;
}

/* nested records: the prefix ends inside the first field */
struct prefix_outer {
  struct prefix_pair inner;
  int* tail;
};

int memset_prefix_of_nested_record_bad(void) {
  struct prefix_outer o;
  memset(&o, 0, sizeof(int));
  return *o.tail;
}

int memset_prefix_of_nested_record_ok(void) {
  struct prefix_outer o;
  memset(&o, 0, sizeof(int));
  return o.inner.code;
}

/* a record whose layout the tenv does not describe is still taken as written in full */
struct __attribute__((packed)) prefix_packed {
  char tag;
  int* ptr;
};

int memset_prefix_of_packed_record_ok(void) {
  struct prefix_packed s;
  memset(&s, 0, 1);
  return s.ptr == NULL;
}

struct prefix_bits {
  unsigned flag : 1;
  int* ptr;
};

int memset_prefix_of_bit_field_record_ok(void) {
  struct prefix_bits s;
  memset(&s, 0, sizeof(int));
  return s.ptr == NULL;
}

/* arrays are written in full */
int memset_array_ok(void) {
  char buf[8];
  memset(buf, 0, sizeof buf);
  return buf[1];
}

int memcpy_array_ok(const int* src) {
  int a[4];
  memcpy(a, src, sizeof a);
  return a[1];
}

/* a heap record */
int memset_prefix_of_heap_record_bad(void) {
  struct prefix_pair* p = malloc(sizeof(struct prefix_pair));
  if (p == NULL) {
    return 0;
  }
  memset(p, 0, offsetof(struct prefix_pair, ptr));
  int* q = p->ptr;
  free(p);
  return *q;
}
