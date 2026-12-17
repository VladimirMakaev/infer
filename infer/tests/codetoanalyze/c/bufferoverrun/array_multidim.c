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

// The row index of an argument is not checked, and the row it selects is
// checked only against its own length.
void FN_pass_local_2d_arr_row_out_of_range_Bad() {
  char a[4][8];
  write_row_index(a[4], 0);
}
