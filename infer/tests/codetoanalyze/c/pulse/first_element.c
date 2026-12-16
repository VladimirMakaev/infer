/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The first element of an array is at the address of the array: what is
// written through `p[0]` is read through `*p`, and the other way round.

void deref_write_index_read_ok(void) {
  int a[2] = {7, 8};
  int* q = a;
  *q = 0;
  if (q[0] == 7) {
    int* p = 0;
    *p = 1;
  }
}

void deref_write_index_read_bad(void) {
  int a[2] = {7, 8};
  int* q = a;
  *q = 0;
  if (q[0] == 0) {
    int* p = 0;
    *p = 1;
  }
}

void deref_write_keeps_second_element_bad(void) {
  int a[2] = {7, 8};
  int* q = a;
  *q = 0;
  if (q[1] == 8) {
    int* p = 0;
    *p = 1;
  }
}

void index_write_deref_read_ok(void) {
  int a[2];
  a[0] = 7;
  int* q = a;
  if (*q != 7) {
    int* p = 0;
    *p = 1;
  }
}

void index_write_deref_read_bad(void) {
  int a[2];
  a[0] = 7;
  int* q = a;
  if (*q == 7) {
    int* p = 0;
    *p = 1;
  }
}

void array_deref_write_index_read_ok(void) {
  int a[2];
  *a = 7;
  if (a[0] != 7) {
    int* p = 0;
    *p = 1;
  }
}

void array_deref_write_index_read_bad(void) {
  int a[2];
  *a = 7;
  if (a[0] == 7) {
    int* p = 0;
    *p = 1;
  }
}

void offset_zero_write_index_read_ok(void) {
  int a[2] = {7, 8};
  *(a + 0) = 0;
  if (a[0] == 7) {
    int* p = 0;
    *p = 1;
  }
}

void offset_zero_write_index_read_bad(void) {
  int a[2] = {7, 8};
  *(a + 0) = 0;
  if (a[0] == 0) {
    int* p = 0;
    *p = 1;
  }
}

void scalar_index_read_ok(void) {
  int x = 7;
  int* q = &x;
  if (q[0] != 7) {
    int* p = 0;
    *p = 1;
  }
}

void scalar_index_read_bad(void) {
  int x = 7;
  int* q = &x;
  if (q[0] == 7) {
    int* p = 0;
    *p = 1;
  }
}

// The address computed by `&a[0]` keeps a cell of its own: that a subscript
// names an element that is not an array itself is only known for the lvalue
// that is read or written.
void FP_element_address_ok(void) {
  int a[2];
  if (&a[0] != a) {
    int* p = 0;
    *p = 1;
  }
}

void nested_rows_ok(void) {
  int t[2][3] = {{1, 2, 3}, {4, 5, 6}};
  if (t[0][1] != 2 || t[1][0] != 4) {
    int* p = 0;
    *p = 1;
  }
}

void nested_rows_bad(void) {
  int t[2][3] = {{1, 2, 3}, {4, 5, 6}};
  if (t[0][1] == 2 && t[1][0] == 4) {
    int* p = 0;
    *p = 1;
  }
}

void row_pointer_ok(void) {
  int t[2][3] = {{1, 2, 3}, {4, 5, 6}};
  int* row = t[0];
  row[1] = 7;
  if (t[1][0] != 4) {
    int* p = 0;
    *p = 1;
  }
}

void row_pointer_bad(void) {
  int t[2][3] = {{1, 2, 3}, {4, 5, 6}};
  int* row = t[0];
  row[1] = 7;
  if (t[1][0] == 4) {
    int* p = 0;
    *p = 1;
  }
}

struct cell {
  int f;
};

void struct_element_field_ok(void) {
  struct cell arr[2];
  arr->f = 5;
  if (arr[0].f != 5) {
    int* p = 0;
    *p = 1;
  }
}

void struct_element_field_bad(void) {
  struct cell arr[2];
  arr->f = 5;
  if (arr[0].f == 5) {
    int* p = 0;
    *p = 1;
  }
}

static void write_deref(int* p) { *p = 0; }

static void write_index(int* p) { p[0] = 0; }

static void write_at(int* p, int i) { p[i] = 0; }

static int read_deref(const int* p) { return *p; }

static int read_index(const int* p) { return p[0]; }

static int read_at(const int* p, int i) { return p[i]; }

static int read_both_forms(const int* p, int i) { return *p + p[i]; }

void callee_deref_write_ok(void) {
  int a[2] = {7, 8};
  write_deref(a);
  if (a[0] == 7) {
    int* p = 0;
    *p = 1;
  }
}

void callee_deref_write_bad(void) {
  int a[2] = {7, 8};
  write_deref(a);
  if (a[0] == 0) {
    int* p = 0;
    *p = 1;
  }
}

void callee_index_write_scalar_ok(void) {
  int x = 7;
  write_index(&x);
  if (x == 7) {
    int* p = 0;
    *p = 1;
  }
}

void callee_index_write_scalar_bad(void) {
  int x = 7;
  write_index(&x);
  if (x == 0) {
    int* p = 0;
    *p = 1;
  }
}

void callee_symbolic_index_write_scalar_ok(void) {
  int x = 7;
  write_at(&x, 0);
  if (x == 7) {
    int* p = 0;
    *p = 1;
  }
}

void callee_symbolic_index_write_scalar_bad(void) {
  int x = 7;
  write_at(&x, 0);
  if (x == 0) {
    int* p = 0;
    *p = 1;
  }
}

void callee_deref_read_array_ok(void) {
  int a[2] = {7, 8};
  if (read_deref(a) != 7) {
    int* p = 0;
    *p = 1;
  }
}

void callee_deref_read_array_bad(void) {
  int a[2] = {7, 8};
  if (read_deref(a) == 7) {
    int* p = 0;
    *p = 1;
  }
}

void callee_index_read_scalar_ok(void) {
  int x = 7;
  if (read_index(&x) != 7) {
    int* p = 0;
    *p = 1;
  }
}

void callee_index_read_scalar_bad(void) {
  int x = 7;
  if (read_index(&x) == 7) {
    int* p = 0;
    *p = 1;
  }
}

void callee_symbolic_index_read_scalar_ok(void) {
  int x = 7;
  if (read_at(&x, 0) != 7) {
    int* p = 0;
    *p = 1;
  }
}

void callee_symbolic_index_read_scalar_bad(void) {
  int x = 7;
  if (read_at(&x, 0) == 7) {
    int* p = 0;
    *p = 1;
  }
}

void callee_reads_both_forms_ok(void) {
  int a[2] = {3, 4};
  if (read_both_forms(a, 0) != 6) {
    int* p = 0;
    *p = 1;
  }
}

void callee_reads_both_forms_bad(void) {
  int a[2] = {3, 4};
  if (read_both_forms(a, 0) == 6) {
    int* p = 0;
    *p = 1;
  }
}

void callee_reads_second_element_bad(void) {
  int a[2] = {3, 4};
  if (read_both_forms(a, 1) == 7) {
    int* p = 0;
    *p = 1;
  }
}

static int read_cell(int (*t)[3], int i, int j) { return t[i][j]; }

void callee_nested_rows_ok(void) {
  int t[2][3] = {{1, 2, 3}, {4, 5, 6}};
  if (read_cell(t, 0, 1) != 2 || read_cell(t, 1, 0) != 4) {
    int* p = 0;
    *p = 1;
  }
}

void callee_nested_rows_bad(void) {
  int t[2][3] = {{1, 2, 3}, {4, 5, 6}};
  if (read_cell(t, 0, 1) == 2 && read_cell(t, 1, 0) == 4) {
    int* p = 0;
    *p = 1;
  }
}

// Element 0 of a character type may be one byte of a larger object: writing
// it does not make the whole object 0.

void byte_view_keeps_int_bad(void) {
  unsigned int x = 0x01010101;
  unsigned char* q = (unsigned char*)&x;
  q[0] = 0;
  if (x != 0) {
    int* p = 0;
    *p = 1;
  }
}

void void_byte_view_keeps_int_bad(void) {
  unsigned int x = 0x01010101;
  void* v = &x;
  unsigned char* q = v;
  q[0] = 0;
  if (x != 0) {
    int* p = 0;
    *p = 1;
  }
}

static void clear_first_byte(unsigned char* q) { q[0] = 0; }

void callee_byte_view_keeps_int_bad(void) {
  unsigned int x = 0x01010101;
  clear_first_byte((unsigned char*)&x);
  if (x != 0) {
    int* p = 0;
    *p = 1;
  }
}

static void clear_byte(unsigned char* q, int i) { q[i] = 0; }

void callee_symbolic_byte_view_keeps_int_bad(void) {
  unsigned int x = 0x01010101;
  clear_byte((unsigned char*)&x, 0);
  if (x != 0) {
    int* p = 0;
    *p = 1;
  }
}

// the storage is not known to be made of characters: element 0 of a character
// type keeps a cell of its own, even when it is the whole object
void FP_byte_array_deref_write_index_read_ok(void) {
  unsigned char b[2] = {7, 8};
  unsigned char* q = b;
  *q = 0;
  if (q[0] == 7) {
    int* p = 0;
    *p = 1;
  }
}
