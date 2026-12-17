/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>
#include <stdint.h>
#include <string.h>

struct memcpy_scalar_node {
  unsigned char tag;
  int zoom;
};

// the zoom is there when the first byte, the tag, is 255
struct memcpy_scalar_node* memcpy_scalar_tagged(struct memcpy_scalar_node* n) {
  if (n == NULL) {
    return NULL;
  }
  unsigned char tag;
  memcpy(&tag, n, 1);
  return tag == 255 ? n : NULL;
}

int memcpy_scalar_repeated_guarded_call_ok(struct memcpy_scalar_node* n) {
  return memcpy_scalar_tagged(n) ? memcpy_scalar_tagged(n)->zoom : 0;
}

int memcpy_scalar_tag_zero_bad() {
  struct memcpy_scalar_node n = {0, 1};
  return memcpy_scalar_tagged(&n)->zoom;
}

struct memcpy_scalar_bits {
  unsigned char tag : 4;
  unsigned char rest : 4;
};

// the first byte holds both bit-fields
int memcpy_scalar_bit_field_first_member_bad() {
  struct memcpy_scalar_bits b;
  b.tag = 15;
  b.rest = 1;
  unsigned char t;
  memcpy(&t, &b, 1);
  if (t != 15) {
    int* q = NULL;
    return *q;
  }
  return t;
}

#define MEMCPY_SCALAR_NULL_READ() (*(int*)NULL)

// The type of a pointer says nothing of the object it points to: the views below read or write
// part of a uint32_t holding 256, whose first byte is 0 on little-endian targets.
int memcpy_scalar_byte_view_source_bad() {
  uint32_t word = 256;
  const unsigned char* view = (const unsigned char*)&word;
  unsigned char byte;
  memcpy(&byte, view, 1);
  if (byte == 0) {
    return MEMCPY_SCALAR_NULL_READ();
  }
  return 0;
}

int memcpy_scalar_byte_view_memmove_bad() {
  uint32_t word = 256;
  const unsigned char* view = (const unsigned char*)&word;
  unsigned char byte;
  memmove(&byte, view, 1);
  if (byte == 0) {
    return MEMCPY_SCALAR_NULL_READ();
  }
  return 0;
}

int memcpy_scalar_signed_view_source_bad() {
  uint32_t word = UINT32_MAX;
  const int32_t* view = (const int32_t*)&word;
  int32_t value;
  memcpy(&value, view, sizeof value);
  if (value == -1) {
    return MEMCPY_SCALAR_NULL_READ();
  }
  return 0;
}

int memcpy_scalar_float_view_source_bad() {
  uint32_t word = 0x3f800000;
  const float* view = (const float*)&word;
  float value;
  memcpy(&value, view, sizeof value);
  if (value == 1.0f) {
    return MEMCPY_SCALAR_NULL_READ();
  }
  return 0;
}

// the conversion to _Bool makes the count 1
int memcpy_scalar_bool_count_bad() {
  uint32_t word = 256, dst = 0;
  memcpy(&dst, &word, (_Bool)sizeof word);
  if (dst == 0) {
    return MEMCPY_SCALAR_NULL_READ();
  }
  return 0;
}

struct memcpy_scalar_inner {
  unsigned char tag;
};

struct memcpy_scalar_outer {
  struct memcpy_scalar_inner inner;
  int tail;
};

// a write through a byte view of a nested record changes the first byte of the outer one
int memcpy_scalar_nested_byte_view_write_bad() {
  struct memcpy_scalar_outer obj = {{0}, 3};
  *(unsigned char*)&obj.inner = 9;
  unsigned char byte;
  memcpy(&byte, &obj, 1);
  if (byte == 9) {
    return MEMCPY_SCALAR_NULL_READ();
  }
  return 0;
}

struct memcpy_scalar_first_word {
  uint32_t word;
  int tail;
};

// indexed byte writes change part of the word that is copied whole afterwards
int memcpy_scalar_indexed_write_record_bad() {
  struct memcpy_scalar_first_word obj = {0, 5};
  unsigned char* bytes = (unsigned char*)&obj;
  bytes[1] = 1;
  uint32_t dst;
  memcpy(&dst, &obj, sizeof dst);
  if (dst == 256) {
    return MEMCPY_SCALAR_NULL_READ();
  }
  return 0;
}

int memcpy_scalar_indexed_write_scalar_bad() {
  uint32_t word = 0;
  unsigned char* bytes = (unsigned char*)&word;
  bytes[1] = 1;
  uint32_t dst;
  memcpy(&dst, &word, sizeof dst);
  if (dst == 256) {
    return MEMCPY_SCALAR_NULL_READ();
  }
  return 0;
}

// a one-byte store through a cast leaves the other bytes: the word is 0x100, not 0
int memcpy_scalar_narrow_store_then_copy_bad() {
  uint32_t word = 0x1ff;
  *(unsigned char*)&word = 0;
  uint32_t dst;
  memcpy(&dst, &word, sizeof dst);
  if (dst == 0x100) {
    return MEMCPY_SCALAR_NULL_READ();
  }
  return 0;
}

void memcpy_scalar_clear_first_byte(unsigned char* p) { *p = 0; }

// the same one-byte store, in a callee
int memcpy_scalar_callee_narrow_store_then_copy_bad() {
  uint32_t word = 0x1ff;
  memcpy_scalar_clear_first_byte((unsigned char*)&word);
  uint32_t dst;
  memcpy(&dst, &word, sizeof dst);
  if (dst == 0x100) {
    return MEMCPY_SCALAR_NULL_READ();
  }
  return 0;
}

// a byte view of the destination reads one byte of the copied word
int memcpy_scalar_destination_read_through_view_bad() {
  uint32_t word = 256, dst;
  const unsigned char* view = (const unsigned char*)&dst;
  memcpy(&dst, &word, sizeof dst);
  if (*view == 0) {
    return MEMCPY_SCALAR_NULL_READ();
  }
  return 0;
}

// memset writes every byte: the word is 0x01010101, not 1
int memcpy_scalar_memset_then_copy_bad() {
  uint32_t word;
  memset(&word, 1, sizeof word);
  uint32_t dst;
  memcpy(&dst, &word, sizeof dst);
  if (dst != 1) {
    return MEMCPY_SCALAR_NULL_READ();
  }
  return 0;
}

union memcpy_scalar_bytes {
  unsigned char a;
  unsigned char b;
};

// the members of a union share their bytes: writing b writes a
int memcpy_scalar_union_sibling_bad() {
  union memcpy_scalar_bytes u;
  u.a = 0;
  u.b = 7;
  unsigned char dst;
  memcpy(&dst, &u.a, 1);
  return dst == 7 ? MEMCPY_SCALAR_NULL_READ() : 0;
}

int memcpy_scalar_union_sibling_memmove_bad() {
  union memcpy_scalar_bytes u;
  u.a = 0;
  u.b = 7;
  unsigned char dst;
  memmove(&dst, &u.a, 1);
  return dst == 7 ? MEMCPY_SCALAR_NULL_READ() : 0;
}

union memcpy_scalar_header_view {
  struct memcpy_scalar_inner header;
  unsigned char other;
};

int memcpy_scalar_nested_union_sibling_bad() {
  union memcpy_scalar_header_view u;
  u.header.tag = 0;
  u.other = 7;
  unsigned char dst;
  memcpy(&dst, &u.header, 1);
  return dst == 7 ? MEMCPY_SCALAR_NULL_READ() : 0;
}

// a pointer to a union member, read after a write through the other member
int memcpy_scalar_pointer_into_union_bad() {
  union memcpy_scalar_header_view u;
  u.header.tag = 0;
  const struct memcpy_scalar_inner* header = &u.header;
  u.other = 7;
  unsigned char dst;
  memcpy(&dst, header, 1);
  return dst == 7 ? MEMCPY_SCALAR_NULL_READ() : 0;
}

// fields of a struct do not share bytes: the copy of a is 0
int memcpy_scalar_struct_sibling_ok() {
  struct memcpy_scalar_pair {
    unsigned char a, b;
  } s;
  s.a = 0;
  s.b = 7;
  unsigned char dst;
  memcpy(&dst, &s.a, 1);
  return dst == 7 ? MEMCPY_SCALAR_NULL_READ() : 0;
}

struct memcpy_scalar_row {
  unsigned char tag;
  unsigned char pad;
};

// an element pointer, read after a write through a byte view of the whole array
int memcpy_scalar_array_element_byte_view_bad() {
  struct memcpy_scalar_row rows[2];
  rows[1].tag = 0;
  const struct memcpy_scalar_row* row = &rows[1];
  unsigned char* bytes = (unsigned char*)&rows;
  bytes[sizeof rows[0]] = 7;
  unsigned char dst;
  memcpy(&dst, row, 1);
  return dst == 7 ? MEMCPY_SCALAR_NULL_READ() : 0;
}

// the same with the element pointer computed by pointer arithmetic on heap storage
int memcpy_scalar_heap_element_arithmetic_bad(struct memcpy_scalar_row* rows) {
  rows[1].tag = 0;
  const struct memcpy_scalar_row* row = rows + 1;
  ((unsigned char*)rows)[sizeof *rows] = 7;
  unsigned char dst;
  memcpy(&dst, row, 1);
  return dst == 7 ? MEMCPY_SCALAR_NULL_READ() : 0;
}

// memcpy and memmove return their destination: a byte view of it reads one byte of the word, 0 here
int memcpy_scalar_returned_destination_byte_view_bad() {
  uint32_t src = 0x100, dst;
  const unsigned char* view = memcpy(&dst, &src, sizeof dst);
  if (*view == 0) {
    return MEMCPY_SCALAR_NULL_READ();
  }
  return 0;
}

int memcpy_scalar_memmove_returned_destination_byte_view_bad() {
  uint32_t src = 0x100, dst;
  const unsigned char* view = memmove(&dst, &src, sizeof dst);
  if (*view == 0) {
    return MEMCPY_SCALAR_NULL_READ();
  }
  return 0;
}

struct memcpy_scalar_payload {
  uint32_t field;
};

int memcpy_scalar_field_returned_destination_byte_view_bad() {
  uint32_t src = 0x100;
  struct memcpy_scalar_payload dst;
  const unsigned char* view = memcpy(&dst.field, &src, sizeof dst.field);
  if (*view == 0) {
    return MEMCPY_SCALAR_NULL_READ();
  }
  return 0;
}

// a one-byte store through the returned destination, then a whole copy of it: 0x1ff becomes 0x100
int memcpy_scalar_returned_destination_narrow_store_then_copy_bad() {
  uint32_t input = 0x1ff, word, out;
  unsigned char* view = memcpy(&word, &input, sizeof word);
  *view = 0;
  memcpy(&out, &word, sizeof out);
  if (out == 0x100) {
    return MEMCPY_SCALAR_NULL_READ();
  }
  return 0;
}

// FP: a destination whose returned alias is used is not read, even through a view of its own type
int FP_memcpy_scalar_returned_destination_same_type_ok() {
  uint32_t src = 0x100, dst;
  const uint32_t* view = memcpy(&dst, &src, sizeof dst);
  if (*view != 0x100) {
    return MEMCPY_SCALAR_NULL_READ();
  }
  return 0;
}

// a whole word copied from a word: the copy is 1
int memcpy_scalar_whole_word_ok() {
  uint32_t word = 1, dst = 0;
  memcpy(&dst, &word, sizeof dst);
  if (dst == 0) {
    return MEMCPY_SCALAR_NULL_READ();
  }
  return 0;
}

int memcpy_scalar_whole_word_bad() {
  uint32_t word = 1, dst = 0;
  memcpy(&dst, &word, sizeof dst);
  if (dst == 1) {
    return MEMCPY_SCALAR_NULL_READ();
  }
  return 0;
}
