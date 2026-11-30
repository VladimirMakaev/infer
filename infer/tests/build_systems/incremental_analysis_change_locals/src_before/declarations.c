/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The test analyses src_after/ from scratch, then src_before/ incrementally on top of its results.
// In this file the two versions differ only in which variable is declared or used where, so the
// instructions are the same up to a renaming of the variables. The names say what the incremental
// analysis of src_before/ must report.

// the two declarations are swapped, so the array that is written to shrinks from 4 to 3
int swapped_declarations_bad() {
  int b[4];
  int a[3];
  a[3] = 1;
  return a[3];
}

// the two declarations are swapped, so the array that is written to grows from 3 to 4
int swapped_declarations_ok() {
  int b[3];
  int a[4];
  a[3] = 1;
  return a[3];
}

// the same arrays are declared, but the write goes to the shorter one
int accessed_local_switches_bad() {
  int a[4];
  int b[3];
  b[3] = 1;
  return b[3];
}

// only the name of the local changes: the summary is reused and the overrun is still reported
int renamed_local_bad() {
  int b[3];
  b[3] = 1;
  return b[3];
}

// the two formals are swapped, so the index is the second argument instead of the first
int write_at(int j, int i) {
  int buf[3];
  buf[i] = 1;
  return buf[0];
}

int call_with_swapped_formals_bad() { return write_at(0, 3); }

int global_zero = 0;
int global_three = 3;

// the two globals are swapped, so the index is 3 instead of 0
int swapped_globals_bad() {
  int buf[3];
  buf[global_three] = 1;
  return global_zero;
}
