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

/* Known false negative: a size that is not a constant is taken to cover the whole object. Through
   a [void *] it is usually the size of the object, and anything else would report its fields as
   uninitialized; here [n] may be short, even zero. */
int FN_memset_variable_size_bad(size_t n) {
  struct prefix_pair s;
  memset(&s, 0, n);
  return s.code + (s.ptr == NULL);
}

int memset_variable_whole_size_ok(void) {
  struct prefix_pair s;
  size_t n = sizeof s;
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

/* Known false negatives: a record whose layout the tenv does not describe, packed or with a
   bit-field, is still taken as written in full, also when only its first bytes are */
struct __attribute__((packed)) prefix_packed {
  char tag;
  int* ptr;
};

int FN_memset_prefix_of_packed_record_bad(void) {
  struct prefix_packed s;
  memset(&s, 0, 1);
  return s.ptr == NULL;
}

int memset_packed_record_whole_ok(void) {
  struct prefix_packed s;
  memset(&s, 0, sizeof s);
  return s.ptr == NULL;
}

struct prefix_bits {
  unsigned flag : 1;
  int* ptr;
};

int FN_memset_prefix_of_bit_field_record_bad(void) {
  struct prefix_bits s;
  memset(&s, 0, sizeof(int));
  return s.ptr == NULL;
}

int memset_bit_field_record_whole_ok(void) {
  struct prefix_bits s;
  memset(&s, 0, sizeof s);
  return s.ptr == NULL;
}

/* array elements after the bytes keep their values */
struct prefix_slots {
  int* slots[2];
  unsigned tag;
};

int memset_prefix_keeps_later_element_bad(void) {
  struct prefix_slots s;
  s.slots[0] = &prefix_global;
  s.slots[1] = NULL;
  s.tag = 1;
  memset(&s, 0, sizeof(int*));
  return *s.slots[1];
}

int memset_prefix_zeroes_first_element_bad(void) {
  struct prefix_slots s;
  s.slots[0] = &prefix_global;
  s.slots[1] = &prefix_global;
  s.tag = 1;
  memset(&s, 0, sizeof(int*));
  return *s.slots[0];
}

int memset_prefix_keeps_later_element_ok(void) {
  struct prefix_slots s;
  s.slots[0] = NULL;
  s.slots[1] = &prefix_global;
  s.tag = 1;
  memset(&s, 0, sizeof(int*));
  return *s.slots[1] + (int)s.tag;
}

/* memset writes the converted byte into every byte: 1 makes 0x01010101 here, not 1 */
struct prefix_word {
  unsigned code;
  int* ptr;
};

int memset_byte_pattern_bad(void) {
  struct prefix_word s = {0, NULL};
  memset(&s, 1, sizeof s.code);
  if (s.code != 1) {
    return *s.ptr;
  }
  return 0;
}

int memset_byte_pattern_ok(void) {
  struct prefix_word s = {0, NULL};
  memset(&s, 1, sizeof s.code);
  if (s.code == 1) {
    return *s.ptr;
  }
  return 0;
}

/* a [sizeof] of another type writes that many bytes */
struct prefix_bytes8 {
  unsigned char bytes[8];
};

struct prefix_two_pointers {
  int* first;
  int* tail;
};

int memcpy_other_type_keeps_tail_bad(const struct prefix_bytes8* src) {
  struct prefix_two_pointers d;
  d.tail = NULL;
  memcpy(&d, src, sizeof(struct prefix_bytes8));
  return *d.tail;
}

/* a copy of a record onto itself, or within it, writes only the bytes it is given */
int memmove_self_prefix_bad(void) {
  struct prefix_pair s;
  s.code = 1;
  memmove(&s, &s, offsetof(struct prefix_pair, ptr));
  return *s.ptr;
}

int memmove_overlapping_prefix_bad(void) {
  struct prefix_pair s;
  s.code = 1;
  memmove(&s, (char*)&s + 2, 2);
  return *s.ptr;
}

/* a copy of an object of the type of a first field, also nested through first fields, writes that
   object; an array of the size of a first field is copied as bytes */
struct prefix_h {
  int* p;
};

struct prefix_m {
  struct prefix_h inner;
  unsigned n;
};

struct prefix_d {
  struct prefix_m middle;
  unsigned flags;
};

int memcpy_first_field_object_null_bad(void) {
  struct prefix_h src = {NULL};
  struct prefix_m dst;
  memcpy(&dst, &src, sizeof src);
  return *dst.inner.p;
}

int memcpy_nested_first_object_null_bad(void) {
  struct prefix_h src = {NULL};
  struct prefix_d dst;
  memcpy(&dst, &src, sizeof src);
  return *dst.middle.inner.p;
}

int memmove_nested_first_object_null_bad(void) {
  struct prefix_h src = {NULL};
  struct prefix_d dst;
  memmove(&dst, &src, sizeof src);
  return *dst.middle.inner.p;
}

int memcpy_nested_first_object_ok(void) {
  struct prefix_h src = {&prefix_global};
  struct prefix_d dst;
  memcpy(&dst, &src, sizeof src);
  return *dst.middle.inner.p;
}

int memcpy_nested_first_object_keeps_flags_bad(void) {
  struct prefix_h src = {&prefix_global};
  struct prefix_d dst;
  memcpy(&dst, &src, sizeof src);
  return (int)dst.flags;
}

struct prefix_bytes_tail {
  char bytes[8];
  int* tail;
};

int memcpy_first_array_keeps_tail_bad(const char* src) {
  struct prefix_bytes_tail dst;
  dst.tail = NULL;
  memcpy(&dst, src, sizeof dst.bytes);
  return *dst.tail;
}

/* an element whose index the path condition places after the bytes keeps its value; an element
   that may be inside them makes the whole object written */
struct prefix_three_slots {
  int* slots[3];
  unsigned tag;
};

int memset_prefix_keeps_guarded_element_bad(unsigned i) {
  struct prefix_three_slots dst;
  if (i < 1 || i > 2) {
    return 0;
  }
  dst.slots[i] = NULL;
  memset(&dst, 0, sizeof(int*));
  return *dst.slots[i];
}

int memset_prefix_unplaced_element_bad(unsigned i) {
  struct prefix_three_slots dst;
  if (i > 2) {
    return 0;
  }
  dst.slots[i] = NULL;
  memset(&dst, 0, sizeof(int*));
  return *dst.slots[i];
}

/* a fill converts to unsigned char: 256 writes zero bytes */
struct prefix_words_tail {
  unsigned first, second;
  int* tail;
};

int memset_fill_converting_to_zero_ok(void) {
  struct prefix_words_tail dst = {0, 0, NULL};
  memset(&dst, 256, 8);
  if (dst.second != 0) {
    return *dst.tail;
  }
  return 0;
}

int memset_long_fill_converting_to_zero_ok(void) {
  struct prefix_words_tail dst = {0, 0, NULL};
  memset(&dst, 256, sizeof(long));
  if (dst.second != 0) {
    return *dst.tail;
  }
  return 0;
}

int memset_long_fill_converting_to_zero_bad(void) {
  struct prefix_words_tail dst = {0, 0, NULL};
  memset(&dst, 256, sizeof(long));
  if (dst.second == 0) {
    return *dst.tail;
  }
  return 0;
}

/* the size is read after its conversions: (unsigned char)256 is zero */
struct prefix_wide {
  char bytes[256];
};

struct prefix_buffer {
  int* first;
  char buffer[512];
};

int memset_narrowed_size_ok(void) {
  struct prefix_buffer dst;
  dst.first = &prefix_global;
  memset(&dst, 0, (unsigned char)sizeof(struct prefix_wide));
  return *dst.first;
}

int memset_wide_size_bad(void) {
  struct prefix_buffer dst;
  dst.first = &prefix_global;
  memset(&dst, 0, sizeof(struct prefix_wide));
  return *dst.first;
}

/* field alignment: __int128 is aligned to 16 bytes here */
struct prefix_int128 {
  unsigned char tag;
  __int128 payload;
  unsigned char valid;
  void* tail;
};

int memset_int128_record_up_to_tail_ok(void) {
  struct prefix_int128 r;
  memset(&r, 0, offsetof(struct prefix_int128, tail));
  return r.valid;
}

int memset_int128_record_up_to_tail_bad(void) {
  struct prefix_int128 r;
  memset(&r, 0, offsetof(struct prefix_int128, tail));
  return r.tail == NULL;
}

/* Known false negative: explicit_bzero keeps the model of a write of the whole object, which does
   not write a null pointer into the first field */
struct prefix_two_targets {
  int* first;
  int* second;
};

int FN_explicit_bzero_first_pointer_bad(void) {
  struct prefix_two_targets dst = {&prefix_global, &prefix_global};
  explicit_bzero(&dst, sizeof dst.first);
  return *dst.first;
}

/* layouts are computed once per type: twenty levels of doubled records are cheap */
struct prefix_r0 {
  char value;
};
struct prefix_r1 {
  struct prefix_r0 left, right;
};
struct prefix_r2 {
  struct prefix_r1 left, right;
};
struct prefix_r3 {
  struct prefix_r2 left, right;
};
struct prefix_r4 {
  struct prefix_r3 left, right;
};
struct prefix_r5 {
  struct prefix_r4 left, right;
};
struct prefix_r6 {
  struct prefix_r5 left, right;
};
struct prefix_r7 {
  struct prefix_r6 left, right;
};
struct prefix_r8 {
  struct prefix_r7 left, right;
};
struct prefix_r9 {
  struct prefix_r8 left, right;
};
struct prefix_r10 {
  struct prefix_r9 left, right;
};
struct prefix_r11 {
  struct prefix_r10 left, right;
};
struct prefix_r12 {
  struct prefix_r11 left, right;
};
struct prefix_r13 {
  struct prefix_r12 left, right;
};
struct prefix_r14 {
  struct prefix_r13 left, right;
};
struct prefix_r15 {
  struct prefix_r14 left, right;
};
struct prefix_r16 {
  struct prefix_r15 left, right;
};
struct prefix_r17 {
  struct prefix_r16 left, right;
};
struct prefix_r18 {
  struct prefix_r17 left, right;
};
struct prefix_r19 {
  struct prefix_r18 left, right;
};
struct prefix_r20 {
  struct prefix_r19 left, right;
};

void memset_one_byte_of_deep_record_ok(struct prefix_r20* p) { memset(p, 0, 1); }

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
