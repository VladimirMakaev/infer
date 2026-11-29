/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdio.h>
#include <string.h>

extern int unknown_int(void);
extern char* unknown_pointer(void);

/* A memory function given a pointer before the start of a block. */

void memcpy_dest_before_block_Bad() {
  char dst[10];
  char src[10];
  memcpy(dst - 1, src, 4);
}

void memcpy_src_before_block_Bad() {
  char dst[10];
  char src[10];
  memcpy(dst, src - 1, 4);
}

void memmove_dest_before_block_Bad() {
  char buf[100];
  char src[100];
  char* data = buf - 8;
  memmove(data, src, 100);
}

void memset_before_block_Bad() {
  char buf[10];
  memset(buf - 2, 0, 4);
}

void memcpy_int_dest_before_block_Bad() {
  int dst[10];
  int src[10];
  memcpy(dst - 1, src, sizeof(int));
}

void strcpy_dest_before_block_Bad() {
  char buf[10];
  strcpy(buf - 1, "ab");
}

void strncpy_src_before_block_Bad() {
  char dst[10];
  char src[10];
  strcpy(src, "abc");
  strncpy(dst, src - 4, 4);
}

void strcat_dest_before_block_Bad() {
  char buf[10];
  buf[0] = '\0';
  strcat(buf - 1, "a");
}

void fgets_before_block_Bad(FILE* f) {
  char buf[10];
  fgets(buf - 1, 4, f);
}

/* The whole range is before the block: reported once. */
void memcpy_all_before_block_Bad() {
  char dst[10];
  char src[10];
  memcpy(dst - 10, src, 4);
}

void sprintf_dest_before_block_Bad() {
  char buf[10];
  sprintf(buf - 1, "ab");
}

void sprintf_format_dest_before_block_Bad(const char* format) {
  char buf[10];
  sprintf(buf - 1, format);
}

void strncat_dest_before_block_Bad() {
  char buf[10] = "";
  strncat(buf - 1, "abc", 2);
}

/* snprintf checks only the start when its size and offset may be correlated. */
void snprintf_derived_size_before_block_Bad(int i, size_t n) {
  char buf[10];
  if (i >= -2 && i <= -1 && n <= 4) {
    snprintf(buf + i, n, "a");
  }
}

void snprintf_derived_size_inside_block_Ok(int i, size_t n) {
  char buf[10];
  if (i >= 0 && i <= 2 && n <= 4) {
    snprintf(buf + i, n, "a");
  }
}

/* An offset with no lower bound is reported when it is known to be negative. */
void memcpy_unknown_negative_offset_Bad() {
  char dst[10];
  char src[10];
  int i = unknown_int();
  if (i < 0) {
    memcpy(dst + i, src, 4);
  }
}

void sprintf_at(int i, const char* format) {
  char buf[10];
  sprintf(buf + i, format);
}

void call_sprintf_at_unknown_negative_Bad() {
  int i = unknown_int();
  if (i < 0) {
    sprintf_at(i, "abcd");
  }
}

void call_sprintf_at_zero_Ok() { sprintf_at(0, "abcd"); }

/* Nothing is known of where an unknown pointer points: the start of the range is not reported.
   The BUFFER_OVERRUN_U5 is the end check's, as before. */
void FP_copy_from_unknown_pointer_Ok() {
  char dst[10];
  memcpy(dst, unknown_pointer(), 4);
}

/* The same functions on ranges that start inside the block, or at its end. */

void memcpy_inside_block_Good() {
  char dst[10];
  char src[10];
  memcpy(dst + 2, src, 4);
}

void memcpy_empty_at_end_Good() {
  char dst[10];
  char src[10];
  memcpy(dst + 10, src, 0);
}

void memcpy_guarded_offset_Good(int i) {
  char dst[10];
  char src[10];
  if (i >= 0 && i <= 6) {
    memcpy(dst + i, src, 4);
  }
}

void memset_pointer_moved_back_Good() {
  char buf[10];
  char* p = buf + 4;
  memset(p - 4, 0, 10);
}

void sprintf_inside_block_Good() {
  char buf[10];
  sprintf(buf + 1, "ab");
}

void strncat_inside_block_Good() {
  char buf[10] = "";
  strncat(buf, "abc", 2);
}

void strcpy_inside_block_Good() {
  char buf[10];
  strcpy(buf + 1, "ab");
}

/* Through a callee */

void copy4(char* dst, char* src) { memcpy(dst, src, 4); }

void call_copy4_before_block_Bad() {
  char dst[10];
  char src[10];
  copy4(dst - 1, src);
}

void call_copy4_inside_block_Good() {
  char dst[10];
  char src[10];
  copy4(dst + 1, src);
}

void memcpy_at_offset(int i) {
  char dst[10];
  char src[10];
  memcpy(dst + i, src, 4);
}

void call_memcpy_at_offset_minus_one_Bad() { memcpy_at_offset(-1); }

void call_memcpy_at_offset_zero_Good() { memcpy_at_offset(0); }

/* Appending through a moving pointer: the offset loses its correlation with the size left, so a
   start past the end must not be claimed.  The INTEGER_OVERFLOW_L2 on [*size -= n] is a false
   positive of its own, from the same lost correlation. */
static int append(char** buf, size_t* size, const char* s) {
  int n = snprintf(*buf, *size, "%s", s);
  if ((size_t)n > *size) {
    return 0;
  }
  *size -= (size_t)n;
  *buf += n;
  return 1;
}

void FP_snprintf_append_three_times_Ok(const char* a, const char* b) {
  char buffer[30];
  char* buf = buffer;
  size_t size = sizeof(buffer);
  append(&buf, &size, a);
  append(&buf, &size, b);
  append(&buf, &size, "\n");
}

/* The end of the range is still checked. */

void memcpy_end_past_block_Bad() {
  char dst[10];
  char src[20];
  memcpy(dst + 8, src, 4);
}
