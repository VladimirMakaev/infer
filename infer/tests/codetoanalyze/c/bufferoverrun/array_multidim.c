/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

void multidim_arr1_Good() {
  int a[2][3];
  a[1][0] = 0;
}

void multidim_arr1_Bad() {
  int a[2][3];
  a[2][0] = 0;
}

void multidim_arr2_Good() {
  int a[2][3];
  a[1][2] = 0;
}

void multidim_arr2_Bad() {
  int a[2][3];
  a[1][3] = 0;
}

void multidim_arr3_Good() {
  int a[3][2] = {
      {0, 1},
      {0, 2},
      {0, 3},
  };
}

void multidim_arr4_Good() {
  int a[3][2];
  int* p = a;
  *(p + 5) = 0;
}

void multidim_arr4_Bad() {
  int a[3][2];
  int* p = a;
  *(p + 6) = 0;
}

void multidim_arr5_Good() {
  int a[1][10];
  a[0][0] = 0;
  a[0][5] = 0;
}

void multidim_arr5_Bad() {
  int a[1][10];
  a[0][0] = 0;
  a[0][10] = 0;
}

void multidim_arr6_Good() {
  int a[3][2];
  int b[10];
  int* p = a;
  *p = 5;
  b[a[0][0]] = 1;
}

void multidim_arr6_Bad_FN() {
  int a[3][2];
  int b[5];
  int* p = a;
  *p = 5;
  b[a[0][0]] = 1;
}

void multidim_string_init_Good() {
  char a[2][8] = {"ab", "cd"};
  a[1][7] = 0;
}

void multidim_string_init_Bad() {
  char a[2][8] = {"ab", "cd"};
  a[1][8] = 0;
}

char* strcpy(char* dst, const char* src);

// A row of a local multi-dimensional array decays to that row, as a row of a
// global array does (global.c): it is checked against its own length.
void strcpy_local_2d_arr_row_Good() {
  char a[4][8];
  strcpy(a[3], "1234567");
}

void strcpy_local_2d_arr_row_Bad() {
  char a[4][8];
  strcpy(a[3], "12345678");
}

void store_local_2d_arr_row_Good() {
  int a[5][3];
  int* row = a[4];
  row[2] = 0;
}

void store_local_2d_arr_row_Bad() {
  int a[5][3];
  int* row = a[4];
  row[3] = 0;
}

int read_local_3d_arr_row_Good() {
  int a[2][3][4];
  int (*rows)[4] = a[1];
  return rows[2][3];
}

static void write_row_index(char* p, int i) { p[i] = 0; }

void pass_local_2d_arr_row_Good() {
  char a[4][8];
  write_row_index(a[1], 7);
}

void pass_local_2d_arr_row_Bad() {
  char a[4][8];
  write_row_index(a[1], 8);
}

// The row index of an argument is checked against the number of rows, and the
// row it selects against its own length.
void pass_local_2d_arr_row_out_of_range_Bad() {
  char a[4][8];
  write_row_index(a[4], 0);
}

void pass_local_2d_arr_last_row_Good() {
  char a[4][8];
  write_row_index(a[3], 7);
}

void pass_local_2d_arr_row_neg_Bad() {
  char a[4][8];
  write_row_index(a[-1], 0);
}

static void keep_rows(char (*rows)[8]) {}

// `&a[4]` points one past the last row and selects no row
void pass_local_2d_arr_end_of_rows_Good() {
  char a[4][8];
  keep_rows(&a[4]);
}

static void keep_address(const void* p) {}

void pass_local_2d_arr_end_of_rows_as_void_ptr_Good() {
  char a[4][8];
  keep_address(&a[4]);
}

void pass_local_2d_arr_end_of_rows_then_write_Bad() {
  char a[4][8] = {{0}};
  keep_address(&a[4]);
  a[4][0] = 1;
}

// The frontend writes `&a[4]` as `a[4]`: only an argument of the type the row
// decays to is checked, not one converted to `void*` or cast
void FN_pass_local_2d_arr_row_out_of_range_as_void_ptr_Bad() {
  char a[4][8];
  keep_address(a[4]);
}

static void keep_chars(const char* p) {}

void pass_local_2d_arr_end_of_rows_cast_to_char_ptr_Good() {
  char a[4][8];
  keep_chars((const char*)&a[4]);
}

void unknown_use_row(char* p);

void pass_local_2d_arr_row_out_of_range_to_unknown_Bad() {
  char a[4][8];
  unknown_use_row(a[4]);
}

void pass_local_2d_arr_row_out_of_range_through_fn_ptr_Bad(
    void (*use_row)(char*)) {
  char a[4][8];
  use_row(a[4]);
}

void pass_local_2d_arr_rows_loop_Good() {
  char a[4][8];
  for (int i = 0; i < 4; i++) {
    write_row_index(a[i], 7);
  }
}

// A row index is reported only when it is out of range on every path: here
// `i` in [0, 4] reaches row 4, but so does `i` in [3, 4] below, joined from
// paths of which the guard keeps only `i == 3`
void FN_pass_local_2d_arr_rows_loop_Bad() {
  char a[4][8];
  for (int i = 0; i <= 4; i++) {
    write_row_index(a[i], 0);
  }
}

void pass_local_2d_arr_row_under_correlated_guard_Good(int flag) {
  char a[4][8];
  int i, guard;
  if (flag) {
    i = 4;
    guard = 200;
  } else {
    i = 3;
    guard = 201;
  }
  if (guard == 201) {
    keep_chars(a[i]);
  }
}

int unknown_flag(void);

// a past-the-end row and a write past another array are both reported
void pass_local_2d_arr_row_or_write_other_array_Bad() {
  char rows[4][8];
  char bytes[4];
  if (unknown_flag()) {
    keep_chars(rows[4]);
  } else {
    bytes[4] = 1;
  }
}

void pass_local_2d_arr_row_or_write_other_array_param_Bad(int flag) {
  char rows[4][8];
  char bytes[4];
  if (flag) {
    flag = 2;
    keep_chars(rows[4]);
  } else {
    flag = 2;
    bytes[4] = 1;
  }
}

static int read_first_int(int* p) { return p[0]; }

static int read_first_row(int (*rows)[4]) { return rows[0][0]; }

int pass_local_3d_arr_rows_Good() {
  int a[2][3][4];
  read_first_row(a[1]);
  return read_first_int(a[1][2]);
}

int pass_local_3d_arr_inner_row_out_of_range_Bad() {
  int a[2][3][4];
  return read_first_int(a[1][3]);
}

int pass_local_3d_arr_outer_row_out_of_range_Bad() {
  int a[2][3][4];
  return read_first_row(a[2]);
}

// Only the indices that select the row are row indices, not the arrays inside
// an index: `&t[4]` points one past the last element of `t`
void pass_local_2d_arr_row_index_of_end_difference_Good() {
  char rows[4][8];
  char t[4];
  keep_chars(rows[&t[4] - t - 4]);
}

void pass_local_2d_arr_row_index_of_zero_times_difference_Good() {
  char rows[4][8];
  char t[4];
  keep_chars(rows[0 * (&t[4] - &t[0])]);
}

void pass_local_2d_arr_row_index_of_end_row_difference_Good() {
  char rows[4][8];
  char t[4][8];
  keep_chars(rows[&t[4] - &t[3] - 1]);
}

void pass_local_3d_arr_row_index_of_end_difference_Good() {
  char rows[4][8][2];
  char t[4];
  keep_chars(rows[&t[4] - t - 4][0]);
}

void pass_local_3d_arr_inner_row_out_of_range_after_difference_Bad() {
  char rows[4][8][2];
  char t[4];
  keep_chars(rows[&t[4] - t - 4][8]);
}

// The row index and the write past the row are both reported
void strcpy_local_2d_arr_row_out_of_range_too_long_Bad() {
  char rows[4][4];
  int i = 4;
  strcpy(rows[i], "abcd");
}
