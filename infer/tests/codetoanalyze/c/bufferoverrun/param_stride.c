/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <string.h>

/* The array behind a pointer parameter is checked in bytes by models such as memset and memcpy,
   and rescaled when the pointer is cast, so its stride must count bytes. */

void zero_n_ints(int* p, int n) { memset(p, 0, n * sizeof(int)); }

void memset_via_int_param_Bad() {
  int a[4];
  zero_n_ints(a, 5);
}

void memset_via_int_param_Good() {
  int a[4];
  zero_n_ints(a, 4);
}

void memset_int_array_inline_Bad() {
  int a[4];
  memset(a, 0, 5 * sizeof(int));
}

void set_byte(int* p, int i) {
  char* b = (char*)p;
  b[i] = 0;
}

void byte_view_of_int_param_Bad() {
  int a[4];
  set_byte(a, 16);
}

void byte_view_of_int_param_Good() {
  int a[4];
  set_byte(a, 15);
}

void byte_view_of_int_array_inline_Bad() {
  int a[4];
  char* b = (char*)a;
  b[16] = 0;
}

int* same_ints(int* p) { return p; }

void byte_view_of_returned_param_Bad() {
  int a[4];
  char* b = (char*)same_ints(a);
  b[16] = 0;
}

void byte_view_of_returned_param_Good() {
  int a[4];
  char* b = (char*)same_ints(a);
  b[15] = 0;
}

void byte_view_of_joined_param_Bad(int flag) {
  int a[4];
  int* q = flag ? same_ints(a) : a;
  char* b = (char*)q;
  b[16] = 0;
}

void byte_view_of_joined_param_Good(int flag) {
  int a[4];
  int* q = flag ? same_ints(a) : a;
  char* b = (char*)q;
  b[10] = 0;
}

void copy_bytes(char* dst, const char* src, int n) { memcpy(dst, src, n); }

/* A char-sized pointee keeps a stride of 8, so the byte check in copy_bytes sees 8 times the
   destination. */
void FN_memcpy_via_char_param_Bad() {
  char d[4];
  copy_bytes(d, "abcdefg", 7);
}

void memcpy_via_char_param_Good() {
  char d[4];
  copy_bytes(d, "abc", 4);
}

void memcpy_char_array_inline_Bad() {
  char d[4];
  memcpy(d, "abcdefg", 7);
}

void clear_bytes(char* p, int n) { memset(p, 0, n); }

struct pair {
  int x;
  int y;
};

void struct_array_via_char_param_Good() {
  struct pair s[4];
  clear_bytes((char*)s, sizeof(s));
}

void int_array_via_char_param_Good() {
  int a[4];
  clear_bytes((char*)a, sizeof(a));
}
